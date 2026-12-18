package ba.sake.openapi4s

import com.typesafe.scalalogging.LazyLogging

import scala.jdk.CollectionConverters._
import io.swagger.parser.OpenAPIParser

case class OpenApiDefinition(
    namedSchemaDefinitions: NamedSchemaDefinitions,
    pathDefinitions: PathDefinitions,
    servers: List[String] = List.empty,
    /** Schemas of error responses (4xx, 5xx, `default`) across the whole spec, plus `components.responses`. Models
      * reachable from these are always generated, even when filtering by tags.
      */
    errorSchemas: List[SchemaDefinition] = List.empty,
    /** JSON-RPC methods, from an OpenRPC document. */
    rpcMethodDefinitions: List[RpcMethodDefinition] = List.empty,
    /** Errors an OpenRPC document declares, by its methods or in `components.errors`. */
    rpcErrors: List[RpcErrorDefinition] = List.empty
) extends LazyLogging {
  // make OneOf-s come first!
  def normalized: OpenApiDefinition = {
    val sortedDefs = namedSchemaDefinitions.defs.sortWith { (a, b) =>
      (a.schema, b.schema) match {
        case (_: SchemaDefinition.OneOf, _) => true
        case _                              => false
      }
    }
    this.copy(
      namedSchemaDefinitions = namedSchemaDefinitions.copy(defs = sortedDefs)
    )
  }
}

object OpenApiDefinition extends LazyLogging {

  private[openapi4s] sealed abstract class InputKind
  private[openapi4s] object InputKind {
    case object OpenApi extends InputKind
    case object JsonSchema extends InputKind
    case object OpenRpc extends InputKind
  }

  private[openapi4s] case class ParsedInput(definition: OpenApiDefinition, kind: InputKind)

  /** @param inlineBodies
    *   keep inline (unnamed) object/union/map request and response bodies, see [[PathDefinitionsResolver]].
    */
  def parse(url: String, inlineBodies: Boolean = false): OpenApiDefinition = parseInput(url, inlineBodies).definition

  private[openapi4s] def parseInput(url: String, inlineBodies: Boolean = false): ParsedInput =
    OpenRpcDefinition.tryParse(url) match {
      case Some(definition) => ParsedInput(definition, InputKind.OpenRpc)
      case None             =>
        JsonSchemaDefinition.tryParse(url) match {
          case Some(definition) => ParsedInput(definition, InputKind.JsonSchema)
          case None             => ParsedInput(parseOpenApi(url, inlineBodies), InputKind.OpenApi)
        }
    }

  def isJsonSchemaInput(url: String): Boolean = JsonSchemaDefinition.isInput(url)

  private def parseOpenApi(url: String, inlineBodies: Boolean): OpenApiDefinition = {
    val result = new OpenAPIParser().readLocation(url, null, null)
    val openApi = result.getOpenAPI
    val errorMessagesOpt = Option(result.getMessages).map(_.asScala.toSeq).filterNot(_.isEmpty)

    if (openApi == null) {
      val msgs = errorMessagesOpt.getOrElse(Seq.empty).mkString("; ")
      throw new RuntimeException(s"OpenAPI definition at '${url}' is not valid: ${msgs}")
    } else {
      errorMessagesOpt.foreach { errorMessages =>
        val msgs = errorMessages.mkString("; ")
        logger.warn(s"OpenAPI definition at '${url}' had issues: ${msgs}")
      }
      val schemaDefinitionResolver = new SchemaDefinitionResolver()
      val namedSchemaDefinitions = Option(openApi.getComponents) match {
        case Some(components) =>
          schemaDefinitionResolver.resolveNamedSchemas(
            Option(components.getSchemas).map(_.asScala).getOrElse(List.empty).toMap
          )
        case None =>
          NamedSchemaDefinitions(Seq.empty)
      }
      val pathsResolver = new PathDefinitionsResolver(schemaDefinitionResolver, inlineBodies)
      val pathDefinitions = pathsResolver.resolve(openApi.getPaths, namedSchemaDefinitions)
      val componentResponses = Option(openApi.getComponents)
        .flatMap(c => Option(c.getResponses))
        .map(_.asScala.toMap)
        .getOrElse(Map.empty)
      val errorSchemas = pathsResolver.resolveErrorSchemas(openApi.getPaths, componentResponses)
      val servers = Option(openApi.getServers)
        .map(_.asScala.toList.flatMap(server => Option(server.getUrl)))
        .getOrElse(List.empty)
      OpenApiDefinition(namedSchemaDefinitions, pathDefinitions, servers, errorSchemas).normalized
    }
  }
}
