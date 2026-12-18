package ba.sake.openapi4s

import com.typesafe.scalalogging.LazyLogging

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import java.time.Duration
import java.util.Locale
import scala.jdk.CollectionConverters._
import scala.util.Try
import com.fasterxml.jackson.databind.JsonNode
import io.swagger.v3.core.util.Json
import ba.sake.openapi4s.exceptions.UnsupportedSchemaDefinitionException

/** Reads an [[https://spec.open-rpc.org/ OpenRPC]] document: a JSON object with a top-level `openrpc` field.
  *
  * Jackson reads the document's own parts (methods, content descriptors, errors, tags). Schemas are JSON Schemas, like
  * OpenAPI 3.1's, so swagger-parser reads them and the usual [[SchemaDefinitionResolver]] resolves them.
  * `components.schemas` become the models; OpenRPC refers to them as `#/components/schemas/X`, as OpenAPI does.
  *
  * Only local refs (`#/...`) are supported.
  */
object OpenRpcDefinition extends LazyLogging {

  private lazy val httpClient = HttpClient
    .newBuilder()
    .followRedirects(HttpClient.Redirect.NORMAL)
    .connectTimeout(Duration.ofSeconds(10))
    .build()

  def isInput(input: String): Boolean = loadRoot(input).isDefined

  def parse(input: String): OpenApiDefinition =
    tryParse(input).getOrElse {
      throw new RuntimeException(s"Input '$input' is not an OpenRPC document (a JSON object with an 'openrpc' field).")
    }

  private[openapi4s] def tryParse(input: String): Option[OpenApiDefinition] =
    loadRoot(input).map(root => parseDocument(root, input))

  private def parseDocument(root: JsonNode, input: String): OpenApiDefinition = {
    def resolveRef(node: JsonNode, context: String): JsonNode =
      text(node, "$ref") match {
        case Some(ref) if ref.startsWith("#") =>
          val target = root.at(ref.drop(1))
          if (target.isMissingNode) throw new RuntimeException(s"Unresolved ref '$ref' at $context in '$input'.")
          resolveRef(target, ref)
        case Some(ref) =>
          throw new RuntimeException(s"Unsupported ref '$ref' at $context in '$input': only local refs (#/...) work.")
        case None => node
      }

    val resolver = new SchemaDefinitionResolver()
    val componentSchemas = fields(path(root, "components", "schemas")).map { case (name, schemaNode) =>
      name -> JsonSchemaDefinition.parseSchema(schemaNode, name)
    }.toMap
    val namedSchemaDefinitions = resolver.resolveNamedSchemas(componentSchemas)

    def resolveSchema(schemaNode: Option[JsonNode], context: String): SchemaDefinition =
      schemaNode match {
        case Some(node) =>
          try resolver.resolveSchema(JsonSchemaDefinition.parseSchema(node, context), context)
          catch {
            case e: UnsupportedSchemaDefinitionException =>
              logger.warn(e.toString)
              SchemaDefinition.Unknown()
          }
        case None => SchemaDefinition.Unknown()
      }

    def parseError(node: JsonNode, context: String): Option[RpcErrorDefinition] = {
      val error = resolveRef(node, context)
      Option(error.get("code")).filter(_.canConvertToInt).map { code =>
        RpcErrorDefinition(code.asInt, text(error, "message").getOrElse(""))
      }
    }

    val methods = elements(root.get("methods")).zipWithIndex.map { case (rawMethod, idx) =>
      val method = resolveRef(rawMethod, s"methods[$idx]")
      val name = text(method, "name").getOrElse {
        throw new RuntimeException(s"Method methods[$idx] in '$input' has no name.")
      }
      val params = elements(method.get("params")).zipWithIndex.map { case (rawParam, paramIdx) =>
        val param = resolveRef(rawParam, s"method '$name' params[$paramIdx]")
        val paramName = text(param, "name").getOrElse {
          throw new RuntimeException(s"Param $paramIdx of method '$name' in '$input' has no name.")
        }
        RpcParamDefinition(
          name = paramName,
          schema = resolveSchema(Option(param.get("schema")), s"method '$name' param '$paramName'"),
          required = Option(param.get("required")).exists(_.asBoolean(false))
        )
      }
      val result = Option(method.get("result")).map(resolveRef(_, s"method '$name' result")) match {
        case None             => RpcResultDefinition.Notification
        case Some(resultNode) =>
          val schemaNode = Option(resultNode.get("schema"))
          if (schemaNode.exists(isNullSchema)) RpcResultDefinition.Null
          else RpcResultDefinition.Value(resolveSchema(schemaNode, s"method '$name' result"))
      }
      val tags = elements(method.get("tags")).flatMap(tag => text(resolveRef(tag, s"method '$name' tags"), "name"))
      RpcMethodDefinition(
        name = name,
        params = params,
        result = result,
        paramStructure = RpcParamStructure.fromString(text(method, "paramStructure").getOrElse("either")),
        tags = tags,
        summary = text(method, "summary").getOrElse(""),
        description = text(method, "description").getOrElse("")
      )
    }

    val methodErrors = elements(root.get("methods")).flatMap { rawMethod =>
      val method = resolveRef(rawMethod, "methods")
      elements(method.get("errors")).flatMap(parseError(_, s"method '${text(method, "name").getOrElse("")}' errors"))
    }
    val componentErrors = fields(path(root, "components", "errors")).flatMap { case (key, node) =>
      parseError(node, s"components.errors.$key")
    }
    val servers = elements(root.get("servers")).flatMap(text(_, "url"))

    OpenApiDefinition(
      namedSchemaDefinitions = namedSchemaDefinitions,
      pathDefinitions = PathDefinitions(List.empty),
      servers = servers,
      rpcMethodDefinitions = methods,
      rpcErrors = (methodErrors ++ componentErrors).distinct
    ).normalized
  }

  private def isNullSchema(schema: JsonNode): Boolean =
    Option(schema.get("type")).exists { tpe =>
      (tpe.isTextual && tpe.asText == "null") || (tpe.isArray && elements(tpe).map(_.asText) == List("null"))
    }

  private def text(node: JsonNode, field: String): Option[String] =
    Option(node).flatMap(n => Option(n.get(field))).filter(_.isTextual).map(_.asText)

  private def elements(node: JsonNode): List[JsonNode] =
    Option(node).filter(_.isArray).map(_.elements.asScala.toList).getOrElse(List.empty)

  private def fields(node: JsonNode): List[(String, JsonNode)] =
    Option(node)
      .filter(_.isObject)
      .map(_.properties.asScala.toList.map(entry => entry.getKey -> entry.getValue))
      .getOrElse(List.empty)

  private def path(node: JsonNode, names: String*): JsonNode =
    names.foldLeft(node)((current, name) => Option(current).map(_.get(name)).orNull)

  /* ---- loading ---- */

  /** The document's root when the input is a JSON object with an `openrpc` field, else `None`. */
  private def loadRoot(input: String): Option[JsonNode] =
    inputUri(input).flatMap { uri =>
      val root = Option(uri.getScheme).map(_.toLowerCase(Locale.ROOT)) match {
        case Some("http" | "https") if !isYaml(uri) => Try(fetchJson(uri)).toOption
        case Some("http" | "https")                 => None
        case _                                      =>
          val file = Paths.get(uri)
          if (Files.isRegularFile(file) && !isYaml(uri)) Try(Json.mapper().readTree(file.toFile)).toOption else None
      }
      root.filter(r => r != null && r.isObject && r.has("openrpc"))
    }

  private def isYaml(uri: URI): Boolean =
    Option(uri.getPath).map(_.toLowerCase(Locale.ROOT)).exists(p => p.endsWith(".yaml") || p.endsWith(".yml"))

  private def inputUri(input: String): Option[URI] =
    Try(new URI(input)).toOption.filter(_.isAbsolute) match {
      case Some(uri) if Set("file", "http", "https").contains(uri.getScheme.toLowerCase(Locale.ROOT)) => Some(uri)
      case _ => Try(Paths.get(input).toAbsolutePath.normalize.toUri).toOption
    }

  private def fetchJson(uri: URI): JsonNode = {
    val request = HttpRequest
      .newBuilder(uri)
      .timeout(Duration.ofSeconds(30))
      .header("Accept", "application/json, */*")
      .header("User-Agent", "openapi4s")
      .GET()
      .build()
    val response = httpClient.send(request, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8))
    if (response.statusCode() < 200 || response.statusCode() >= 300)
      throw new RuntimeException(s"Could not fetch '$uri': HTTP ${response.statusCode()}.")
    Json.mapper().readTree(response.body())
  }
}
