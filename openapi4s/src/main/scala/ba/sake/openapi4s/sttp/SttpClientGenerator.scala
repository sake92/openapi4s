package ba.sake.openapi4s
package sttp

import com.typesafe.scalalogging.LazyLogging

import java.nio.file.Paths
import scala.collection.mutable
import scala.meta._
import scala.meta.dialects.Scala34
import org.apache.commons.text.CaseUtils
import ba.sake.regenesca._
import ba.sake.openapi4s.exceptions.UnsupportedSchemaException

/** Generates sttp client4 HTTP clients. One `XClient` class per OpenAPI tag, methods per operation, plus a shared
  * `Servers` object with the spec's server URLs.
  *
  * Generated code targets sttp client4 (verified against 4.0.x):
  *   - `import sttp.client4.*`, `import sttp.client4.circe.*`
  *   - `asJson[B]: ResponseAs[Either[ResponseException[String], B]]`
  *   - uri interpolator drops `None` query params
  *   - tupson bodies/responses use `ba.sake.sttp.tupson.asJson` (requires `ba.sake::tupson-sttp` on the classpath)
  */
class SttpClientGenerator(
    config: OpenApiWriter.Config,
    openApiDefinition: OpenApiDefinition,
    modelContract: ModelContract
) extends OpenApiGenerator
    with LazyLogging {

  override def generate(): Seq[GeneratedFileSource] = {
    val groupedByTag = PathDefinitions.groupByTagClassName(openApiDefinition.pathDefinitions.defs)
    val clientSources = groupedByTag.flatMap { case (tagClassName, pathDefinitions) =>
      generateClientSources(tagClassName, pathDefinitions)
    }.toList
    generateServersSource().toList ++ clientSources
  }

  /** One shared `Servers` object holding the spec's top-level server URLs (`server1`, `server2`, ...). */
  private def generateServersSource(): Option[GeneratedFileSource] =
    Option.when(openApiDefinition.servers.nonEmpty) {
      val serverVals = openApiDefinition.servers.zipWithIndex.map { case (url, idx) =>
        q"val ${Pat.Var(Term.Name(s"server${idx + 1}"))}: String = ${Lit.String(url)}"
      }
      val pkg = generatePkgSelect(s"${config.basePackage}.clients")
      GeneratedFileSource(
        Paths.get("clients/Servers.scala"),
        source"""
        // generated with OpenApi4s
        package ${pkg} {
            object Servers { ..${serverVals} }
        }
        """
      )
    }

  private def generateClientSources(
      tagClassName: String,
      pathDefinitions: List[PathDefinition]
  ): List[GeneratedFileSource] = {
    val clientName = tagClassName + "Client"
    val clientTypeName = Type.Name(clientName)
    val takenMethodNames = mutable.Set.empty[String]
    val methodDefs = pathDefinitions.map { pathDef =>
      generateMethodDef(pathDef, takenMethodNames)
    }
    val pkg = generatePkgSelect(s"${config.basePackage}.clients")
    List(
      GeneratedFileSource(
        Paths.get(s"clients/${clientName}.scala"),
        source"""
        // generated with OpenApi4s
        package ${pkg} {
            ..${generateImports()}
            class ${clientTypeName}(baseUrl: String) {
                ..${methodDefs}
            }
        }
        """
      )
    )
  }

  private def generateImports(): List[Import] = {
    if (config.models == "tupson") {
      List(
        // inline bodies are named tuples, whose fields can be dates or UUIDs
        q"import java.time.*",
        q"import java.util.UUID",
        q"import sttp.client4.*",
        q"import ba.sake.tupson.{given, *}",
        q"import ba.sake.sttp.tupson.*",
        GenerationImports.modelWildcardImport(config.basePackage)
      )
    } else {
      List(
        q"import sttp.client4.*",
        q"import sttp.client4.circe.*",
        GenerationImports.modelWildcardImport(config.basePackage)
      )
    }
  }

  private def generateMethodDef(
      pathDef: PathDefinition,
      takenMethodNames: mutable.Set[String]
  ): Defn.Def = {
    val methodName = uniqueName(methodBaseName(pathDef), takenMethodNames)

    // param names are not on the wire, so they are camelCased and made unique, e.g. `X-Request-Id` -> `xRequestId`
    val takenParamNames = mutable.Set.empty[String]
    def paramTermName(raw: String): Term.Name = Term.Name(uniqueName(ScalaIdents.paramName(raw).value, takenParamNames))
    val pathParamNames = pathDef.pathSegments.collect { case PathSegment.Param(name, _) =>
      name -> paramTermName(name)
    }.toMap
    val queryParamNames = pathDef.queryParams.map(qp => qp.name -> paramTermName(qp.name)).toMap
    val headerParamNames = pathDef.headerParams.map(hp => hp.name -> paramTermName(hp.name)).toMap

    // required params first, then the optional ones with defaults
    val requiredParams = mutable.ListBuffer.empty[Term.Param]
    val optionalParams = mutable.ListBuffer.empty[Term.Param]

    // path params
    pathDef.pathSegments.foreach {
      case PathSegment.Param(name, schema) =>
        resolveParamType(
          schema,
          allowNullable = false,
          s"${pathDef.method} '${pathDef.path}' path param"
        ).foreach { tpe =>
          requiredParams += param"${pathParamNames(name)}: ${tpe}"
        }
      case _: PathSegment.Literal =>
    }
    // query params; sttp's uri interpolator drops None and expands a Seq into repeated params (none when empty)
    pathDef.queryParams.foreach { qp =>
      resolveParamType(
        qp.schema,
        allowNullable = true,
        s"${pathDef.method} '${pathDef.path}' query param"
      ).foreach { tpe =>
        val name = queryParamNames(qp.name)
        if (qp.required) requiredParams += param"${name}: ${tpe}"
        else if (isCollection(tpe, "Seq")) optionalParams += param"${name}: ${tpe} = Seq.empty"
        else if (isCollection(tpe, "Set")) optionalParams += param"${name}: ${tpe} = Set.empty"
        else optionalParams += param"${name}: Option[$tpe] = None"
      }
    }
    // header params
    pathDef.headerParams.foreach { hp =>
      resolveParamType(
        hp.schema,
        allowNullable = true,
        s"${pathDef.method} '${pathDef.path}' header param"
      ).foreach { tpe =>
        val name = headerParamNames(hp.name)
        if (hp.required) requiredParams += param"${name}: ${tpe}"
        else optionalParams += param"${name}: Option[$tpe] = None"
      }
    }
    // request body param
    val bodyParamOpt: Option[(Term.Name, Type)] = pathDef.reqBody.flatMap { body =>
      try {
        val tpe = BodyTypes.resolve(
          config,
          body.schema,
          s"${pathDef.method} '${pathDef.path}' req body",
          fallbackAnyType = t"String"
        )
        Some((paramTermName(resolveBodyParamName(body.schema)), tpe))
      } catch {
        case e: UnsupportedSchemaException =>
          logger.warn(e.toString)
          None
      }
    }
    bodyParamOpt.foreach { case (bodyParam, tpe) =>
      requiredParams += param"${bodyParam}: ${tpe}"
    }
    val params = requiredParams ++ optionalParams

    // build request: basicRequest.get(uri"...").header(...)...body(...)...response(...)
    val uriTerm = buildUriTerm(pathDef, pathParamNames, queryParamNames)
    val httpMethod = Term.Name(pathDef.method.toLowerCase)
    var reqTerm: Term = Term.Apply(Term.Select(Term.Name("basicRequest"), httpMethod), List(uriTerm))
    pathDef.headerParams.filter(_.required).foreach { hp =>
      reqTerm = q"${reqTerm}.header(${Lit.String(hp.name)}, ${headerValue(hp, headerParamNames(hp.name))})"
    }
    bodyParamOpt.foreach { case (bodyTerm, _) =>
      // circe's asJson(x) / tupson-sttp's asJson(x) both build a StringBody with ContentType application/json
      reqTerm = q"${reqTerm}.body(asJson(${bodyTerm}))"
    }
    reqTerm = q"${reqTerm}.response(${responseAsExpr(pathDef)})"

    // optional headers use sttp's header(name, Option[String]) overload, which skips None
    pathDef.headerParams.filterNot(_.required).foreach { hp =>
      val name = headerParamNames(hp.name)
      val value = headerValue(hp, q"v")
      val optValue = if (value.structure == q"v".structure) name else q"${name}.map(v => ${value})"
      reqTerm = q"${reqTerm}.header(${Lit.String(hp.name)}, ${optValue})"
    }

    val resTpe = responseType(pathDef)
    q"""def ${Term.Name(methodName)}(..${params.toList}): Request[Either[ResponseException[String], ${resTpe}]] = {
          ${reqTerm}
        }"""
  }

  /** sttp headers take String values. Non-String params (numbers, enums, UUIDs...) go through `toString`; enum cases
    * are named after their wire values, so that yields the right value.
    */
  private def headerValue(hp: HeaderParam, value: Term): Term = {
    val tpe = resolveParamType(hp.schema, allowNullable = false, s"header param '${hp.name}'").getOrElse(t"String")
    if (tpe.structure == t"String".structure) value else q"${value}.toString"
  }

  private def isCollection(tpe: Type, name: String): Boolean = tpe match {
    case Type.Apply.After_4_6_0(Type.Name(`name`), _) => true
    case _                                            => false
  }

  private def responseAsExpr(pathDef: PathDefinition): Term = {
    pathDef.resBody match {
      case Some(_) => q"asJson[${responseType(pathDef)}]"
      // plain asString errors on String, so map through ResponseException explicitly
      case None => q"asString.mapWithMetadata(ResponseAs.deserializeRightCatchingExceptions(_ => ${Lit.Unit()}))"
    }
  }

  private def responseType(pathDef: PathDefinition): Type = {
    pathDef.resBody match {
      case Some(body) =>
        try {
          BodyTypes.resolve(
            config,
            body.schema,
            s"${pathDef.method} '${pathDef.path}' res body",
            fallbackAnyType = t"String"
          )
        } catch {
          case e: UnsupportedSchemaException =>
            logger.warn(e.toString)
            t"String"
        }
      case None => t"Unit"
    }
  }

  /** Derives a readable Scala param name for a request body, e.g. Ref("Pet") -> "pet" */
  private def resolveBodyParamName(schema: SchemaDefinition): String = schema match {
    case SchemaDefinition.Ref(name)      => decapitalize(name)
    case SchemaDefinition.Named(name, _) => decapitalize(name)
    case _                               => "body"
  }

  private def decapitalize(name: String): String =
    if (name.isEmpty) "body" else name.head.toLower + name.tail

  /** Resolves a param schema to a Scala type. Unsupported schemas (e.g. inline enums) fall back to String, never
    * failing generation.
    */
  private def resolveParamType(
      schema: SchemaDefinition,
      allowNullable: Boolean,
      context: String
  ): Option[Type] = {
    try {
      Some(
        SchemaUtils.resolveType(
          schema,
          None,
          None,
          allowNullable = allowNullable,
          context,
          fallbackAnyType = t"String"
        )
      )
    } catch {
      case e: UnsupportedSchemaException =>
        logger.warn(e.toString)
        Some(t"String")
    }
  }

  /** Builds a `uri"..."` interpolator term, e.g. uri"$baseUrl/pet/$petId?status=$status&limit=$limit" */
  private def buildUriTerm(
      pathDef: PathDefinition,
      pathParamNames: Map[String, Term.Name],
      queryParamNames: Map[String, Term.Name]
  ): Term = {
    val parts = mutable.ListBuffer[String]("")
    val args = mutable.ListBuffer[Term](Term.Name("baseUrl"))
    val sb = new StringBuilder
    pathDef.pathSegments.foreach {
      case PathSegment.Literal(value) =>
        sb.append("/").append(value)
      case PathSegment.Param(name, _) =>
        sb.append("/")
        parts += sb.toString()
        sb.clear()
        args += pathParamNames(name)
    }
    val pathStr = sb.toString()
    if (pathDef.queryParams.isEmpty) {
      parts += pathStr
    } else {
      pathDef.queryParams.zipWithIndex.foreach { case (qp, i) =>
        val prefix = if (i == 0) pathStr + "?" else "&"
        parts += prefix + qp.name + "="
        args += queryParamNames(qp.name)
      }
      parts += ""
    }
    Term.Interpolate(Term.Name("uri"), parts.toList.map(Lit.String(_)), args.toList)
  }

  private def methodBaseName(pathDef: PathDefinition): String = {
    if (pathDef.operationId.nonEmpty) {
      // commons-text toCamelCase lowercases the whole string first,
      // so only camelize snake/kebab-case operationIds
      if (pathDef.operationId.exists(c => c == '_' || c == '-'))
        CaseUtils.toCamelCase(pathDef.operationId, false, '_', '-')
      else pathDef.operationId
    } else {
      val segments = pathDef.path
        .dropWhile(_ == '/')
        .split("/")
        .toList
        .map(seg => CaseUtils.toCamelCase(seg.replaceAll("[{}]", ""), true, '_'))
      (pathDef.method.toLowerCase :: segments).mkString
    }
  }

  private def uniqueName(base: String, taken: mutable.Set[String]): String = {
    if (!taken.contains(base)) {
      taken += base
      base
    } else {
      var i = 2
      while (taken.contains(base + i)) i += 1
      taken += base + i
      base + i
    }
  }

  private def generatePkgSelect(pkg: String) = {
    val packageComponents = pkg.split("\\.").toList
    val firstSelect = q"${Term.Name(packageComponents(0))}.${Term.Name(packageComponents(1))}"
    packageComponents.tail.tail.foldLeft(firstSelect) { (a, b) =>
      q"${a}.${Term.Name(b)}"
    }
  }
}
