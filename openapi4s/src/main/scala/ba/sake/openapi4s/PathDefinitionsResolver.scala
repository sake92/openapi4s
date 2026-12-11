package ba.sake.openapi4s

import com.typesafe.scalalogging.LazyLogging

import ba.sake.openapi4s.exceptions.{UnsupportedSchemaDefinitionException, UnsupportedSchemaException}

import scala.annotation.tailrec
import scala.jdk.CollectionConverters._
import io.swagger.v3.oas.models.Paths
import io.swagger.v3.oas.models.responses.ApiResponse

/** @param inlineBodies
  *   keep request/response bodies that are inline (unnamed) objects, unions or maps. Only model backends that can
  *   render them ad hoc (tupson, as named tuples) should enable this.
  */
class PathDefinitionsResolver(
    schemaDefinitionResolver: SchemaDefinitionResolver,
    inlineBodies: Boolean = false
) extends LazyLogging {

  private val ApplicationJson = "application/json"

  def resolve(
      paths: Paths,
      namedSchemas: NamedSchemaDefinitions = NamedSchemaDefinitions(Seq.empty)
  ): PathDefinitions = {
    val namedEnums = namedSchemas.defs.collect { case SchemaDefinition.Named(name, _: SchemaDefinition.Enum) =>
      name
    }.toSet
    val namedByName = namedSchemas.defs.map(d => d.name -> d.schema).toMap
    def prepareBody(schema: SchemaDefinition): SchemaDefinition =
      if (inlineBodies) flattenInlineAllOf(schema, namedByName) else schema
    val pathDefs = Option(paths)
      .map(_.asScala)
      .getOrElse(Map.empty)
      .flatMap { case (pathKey, pathItem) =>
        Option(pathItem.readOperationsMap)
          .map(_.asScala)
          .getOrElse(Map.empty)
          .map { case (method, operation) =>
            /* request */
            val reqBody =
              Option(operation.getRequestBody)
                .flatMap(b => Option(b.getContent))
                .map(_.get(ApplicationJson))
                .flatMap(Option(_)) // java is a minefield of nulls
                .flatMap { mediaType =>
                  val bodySchema = prepareBody(
                    schemaDefinitionResolver.resolveSchema(mediaType.getSchema, s"path ${method} '${pathKey}' req body")
                  )
                  if (isAllowedBodySchema(bodySchema, inlineBodies)) {
                    Some(
                      ReqBodyDefinition(
                        schema = bodySchema,
                        required = operation.getRequestBody.getRequired
                      )
                    )
                  } else {
                    logger.warn(
                      s"Request body schema '${bodySchema}' not allowed (probably an unnamed object) " +
                        s"at path ${method} '${pathKey}'. Skipping."
                    )
                    None
                  }

                }
            /* response */
            val resBody = Option(operation.getResponses)
              .map(_.asScala)
              .getOrElse(Map.empty)
              .find { case (responseKey, _) =>
                responseKey.toIntOption
                  .map(s => s >= 200 && s <= 299)
                  .getOrElse(responseKey == "default")
              }
              .flatMap { case (_, apiResponse) =>
                Option(apiResponse.getContent)
                  .map(_.get(ApplicationJson))
                  .flatMap(Option(_))
                  .flatMap { mediaType =>
                    try {
                      val bodySchema = prepareBody(
                        schemaDefinitionResolver.resolveSchema(
                          mediaType.getSchema,
                          s"path ${method} '${pathKey}' res body"
                        )
                      )
                      if (isAllowedBodySchema(bodySchema, inlineBodies))
                        Some(ResBodyDefinition(schema = bodySchema))
                      else {
                        logger.warn(
                          s"Response body schema '${bodySchema}' not allowed (probably an unnamed object) at path ${method} '${pathKey}'. Skipping."
                        )
                        None
                      }
                    } catch {
                      // skip if "object", no support for structural types etc..
                      case _: UnsupportedSchemaDefinitionException => None
                    }
                  }
              }
            /* path */
            val pathParamsMap = Option(operation.getParameters)
              .map(_.asScala)
              .getOrElse(List.empty)
              .filter(_.getIn == "path")
              .map { param =>
                val paramSchema = primitiveUnionAsString(
                  schemaDefinitionResolver.resolveSchema(
                    param.getSchema,
                    s"path ${method} '${pathKey}' path param '${param.getName}'"
                  )
                )
                if (!isAllowedPathParamSchema(paramSchema, namedEnums))
                  throw new UnsupportedSchemaException(
                    s"Path param schema not allowed: ${paramSchema} (probably an object or array). " +
                      s"Param name: ${param.getName} in ${method} ${pathKey}"
                  )
                param.getName -> paramSchema
              }
              .toMap
            val pathSegments: List[PathSegment] = pathKey
              .dropWhile(_ == '/')
              .split("/")
              .map { rawSegment =>
                if (rawSegment.startsWith("{")) {
                  val pathParamName = rawSegment
                    .dropWhile(_ == '{')
                    .reverse
                    .dropWhile(_ == '}')
                    .reverse
                  val pathParamSchema = pathParamsMap.getOrElse(
                    pathParamName, {
                      logger.warn(
                        s"Path param '${pathParamName}' is in the path template '${pathKey}' " +
                          s"but missing from the parameters list. Defaulting to Str."
                      )
                      SchemaDefinition.Str(None, None, None, None)
                    }
                  )
                  PathSegment.Param(pathParamName, pathParamSchema)
                } else {
                  PathSegment.Literal(rawSegment)
                }
              }
              .toList
            /* query */
            val queryParams =
              Option(operation.getParameters)
                .map(_.asScala)
                .getOrElse(List.empty)
                .filter(_.getIn == "query")
                .flatMap { param =>
                  val paramSchema = primitiveUnionAsString(
                    schemaDefinitionResolver.resolveSchema(
                      param.getSchema,
                      s"path ${method} '${pathKey}' query param '${param.getName}'"
                    )
                  )
                  if (isAllowedQueryParamSchema(paramSchema))
                    Some(QueryParam(param.getName, paramSchema, Option(param.getRequired).exists(_.booleanValue)))
                  else {
                    logger.warn(
                      s"Query param schema not allowed: ${paramSchema} (probably an unnamed object). " +
                        s"Param name: ${param.getName} in ${method} ${pathKey}. Skipping."
                    )
                    None
                  }
                }
                .toList

            /* header */
            val headerParams =
              Option(operation.getParameters)
                .map(_.asScala)
                .getOrElse(List.empty)
                .filter(_.getIn == "header")
                .flatMap { param =>
                  val paramSchema = primitiveUnionAsString(
                    schemaDefinitionResolver.resolveSchema(
                      param.getSchema,
                      s"path ${method} '${pathKey}' header param '${param.getName}'"
                    )
                  )
                  if (isAllowedQueryParamSchema(paramSchema))
                    Some(HeaderParam(param.getName, paramSchema, Option(param.getRequired).exists(_.booleanValue)))
                  else {
                    logger.warn(
                      s"Header param schema not allowed: ${paramSchema} (probably an unnamed object). " +
                        s"Param name: ${param.getName} in ${method} ${pathKey}. Skipping."
                    )
                    None
                  }
                }
                .toList

            PathDefinition(
              method = method.toString,
              path = pathKey,
              pathSegments = pathSegments,
              queryParams = queryParams,
              headerParams = headerParams,
              reqBody = reqBody,
              resBody = resBody,
              tags = Option(operation.getTags).map(_.asScala.toList).getOrElse(List.empty),
              summary = Option(operation.getSummary).getOrElse(""),
              description = Option(operation.getDescription).getOrElse(""),
              operationId = Option(operation.getOperationId).getOrElse("")
            )
          }
          .toList
      }
      .toList
    PathDefinitions(pathDefs)
  }

  /** Schemas of all error responses (4xx, 5xx, `default`) of every operation, plus all `components.responses`. */
  def resolveErrorSchemas(paths: Paths, componentResponses: Map[String, ApiResponse]): List[SchemaDefinition] = {
    def isErrorKey(key: String): Boolean =
      key == "default" || key.headOption.exists(c => c == '4' || c == '5')
    def responseSchemas(response: ApiResponse, context: String): List[SchemaDefinition] =
      Option(response)
        .flatMap(r => Option(r.getContent))
        .map(_.asScala.toList)
        .getOrElse(List.empty)
        .flatMap { case (mediaTypeKey, mediaType) =>
          Option(mediaType).flatMap(mt => Option(mt.getSchema)).flatMap { schema =>
            try Some(schemaDefinitionResolver.resolveSchema(schema, s"${context} (${mediaTypeKey})"))
            catch {
              case e: UnsupportedSchemaDefinitionException =>
                logger.debug(s"Skipping unsupported error response schema at ${context}: ${e.getMessage}")
                None
            }
          }
        }
    val fromOperations = Option(paths)
      .map(_.asScala.toList)
      .getOrElse(List.empty)
      .flatMap { case (pathKey, pathItem) =>
        Option(pathItem.readOperationsMap).map(_.asScala.toList).getOrElse(List.empty).flatMap {
          case (method, operation) =>
            Option(operation.getResponses)
              .map(_.asScala.toList)
              .getOrElse(List.empty)
              .collect {
                case (responseKey, response) if isErrorKey(responseKey) =>
                  responseSchemas(response, s"path ${method} '${pathKey}' error response ${responseKey}")
              }
              .flatten
        }
      }
    val fromComponents = componentResponses.toList.flatMap { case (name, response) =>
      responseSchemas(response, s"components response '${name}'")
    }
    fromOperations ++ fromComponents
  }

  /** Primitives and enums. A `$ref` is allowed only when it points to a named string enum. */
  @tailrec
  private def isAllowedPathParamSchema(schema: SchemaDefinition, namedEnums: Set[String]): Boolean = schema match {
    case _: SchemaDefinition.Str           => true
    case _: SchemaDefinition.Password      => true
    case _: SchemaDefinition.Email         => true
    case _: SchemaDefinition.Base64Bytes   => true
    case _: SchemaDefinition.Int32         => true
    case _: SchemaDefinition.Int64         => true
    case _: SchemaDefinition.Num32         => true
    case _: SchemaDefinition.Num64         => true
    case _: SchemaDefinition.Bool          => true
    case _: SchemaDefinition.Uuid          => true
    case _: SchemaDefinition.Date          => true
    case _: SchemaDefinition.DateTime      => true
    case SchemaDefinition.Opt(innerSchema) => isAllowedPathParamSchema(innerSchema, namedEnums)
    case _: SchemaDefinition.Enum          => true
    case _: SchemaDefinition.EnumLiterals  => true
    case _: SchemaDefinition.Const         => true
    case SchemaDefinition.Arr(_, _, _, _)  => false
    case SchemaDefinition.Ref(name)        => namedEnums.contains(name)
    case _: SchemaDefinition.Named         => false
    case _: SchemaDefinition.Obj           => false
    case _: SchemaDefinition.MapObj        => false
    case _: SchemaDefinition.AllOf         => false
    case _: SchemaDefinition.OneOf         => false
    case _: SchemaDefinition.AnyOf         => false
    case _: SchemaDefinition.Unknown       => false
  }

  @tailrec
  private def isAllowedQueryParamSchema(schema: SchemaDefinition): Boolean = schema match {
    case _: SchemaDefinition.Str                    => true
    case _: SchemaDefinition.Password               => true
    case _: SchemaDefinition.Email                  => true
    case _: SchemaDefinition.Base64Bytes            => true
    case _: SchemaDefinition.Int32                  => true
    case _: SchemaDefinition.Int64                  => true
    case _: SchemaDefinition.Num32                  => true
    case _: SchemaDefinition.Num64                  => true
    case _: SchemaDefinition.Bool                   => true
    case _: SchemaDefinition.Uuid                   => true
    case _: SchemaDefinition.Date                   => true
    case _: SchemaDefinition.DateTime               => true
    case SchemaDefinition.Opt(innerSchema)          => isAllowedQueryParamSchema(innerSchema)
    case _: SchemaDefinition.Enum                   => true
    case _: SchemaDefinition.EnumLiterals           => true
    case _: SchemaDefinition.Const                  => true
    case SchemaDefinition.Arr(innerSchema, _, _, _) => isAllowedQueryParamSchema(innerSchema)
    case _: SchemaDefinition.Ref                    => true
    case _: SchemaDefinition.Named                  => true
    case _: SchemaDefinition.Obj                    => false
    case _: SchemaDefinition.MapObj                 => false
    case _: SchemaDefinition.AllOf                  => false
    case _: SchemaDefinition.OneOf                  => false
    case _: SchemaDefinition.AnyOf                  => false
    case _: SchemaDefinition.Unknown                => false
  }

  /** A union of primitives (e.g. `oneOf: [string, integer]`) in a param is sent as text anyway, so it becomes a String.
    */
  private def primitiveUnionAsString(schema: SchemaDefinition): SchemaDefinition = {
    def isPrimitive(s: SchemaDefinition): Boolean = s match {
      case _: SchemaDefinition.Str | _: SchemaDefinition.Password | _: SchemaDefinition.Email |
          _: SchemaDefinition.Int32 | _: SchemaDefinition.Int64 | _: SchemaDefinition.Num32 |
          _: SchemaDefinition.Num64 | _: SchemaDefinition.Bool | _: SchemaDefinition.Uuid | _: SchemaDefinition.Date |
          _: SchemaDefinition.DateTime | _: SchemaDefinition.Enum | _: SchemaDefinition.EnumLiterals |
          _: SchemaDefinition.Const =>
        true
      case SchemaDefinition.Opt(inner) => isPrimitive(inner)
      case _                           => false
    }
    val asString = SchemaDefinition.Str(None, None, None, None)
    schema match {
      case SchemaDefinition.Opt(inner) => SchemaDefinition.optional(primitiveUnionAsString(inner))
      case SchemaDefinition.OneOf(members, _, _) if members.nonEmpty && members.forall(isPrimitive) => asString
      case SchemaDefinition.AnyOf(members) if members.nonEmpty && members.forall(isPrimitive)       => asString
      case other                                                                                    => other
    }
  }

  /** Merges an inline `allOf` of objects (and `$ref`s to objects) into one object, recursively. Anything else is kept.
    */
  private def flattenInlineAllOf(
      schema: SchemaDefinition,
      namedByName: Map[String, SchemaDefinition]
  ): SchemaDefinition = {
    def objProps(s: SchemaDefinition, seen: Set[String]): Option[List[SchemaProperty]] = s match {
      case SchemaDefinition.Obj(props, _)                     => Some(props)
      case SchemaDefinition.Named(_, inner)                   => objProps(inner, seen)
      case SchemaDefinition.Ref(name) if !seen.contains(name) => namedByName.get(name).flatMap(objProps(_, seen + name))
      case SchemaDefinition.AllOf(members)                    =>
        val parts = members.map(objProps(_, seen))
        Option.when(parts.forall(_.isDefined))(parts.flatten.flatten.distinctBy(_.name))
      case _ => None
    }
    def go(s: SchemaDefinition): SchemaDefinition = s match {
      case allOf: SchemaDefinition.AllOf if allOf.schemas.size > 1 =>
        objProps(allOf, Set.empty).map(props => go(SchemaDefinition.Obj(props))).getOrElse(allOf)
      case obj: SchemaDefinition.Obj =>
        obj.copy(properties = obj.properties.map(p => p.copy(valueSchema = go(p.valueSchema))))
      case SchemaDefinition.Opt(inner)              => SchemaDefinition.optional(go(inner))
      case SchemaDefinition.Arr(inner, mi, ma, uni) => SchemaDefinition.Arr(go(inner), mi, ma, uni)
      case SchemaDefinition.MapObj(value)           => SchemaDefinition.MapObj(value.map(go))
      case SchemaDefinition.OneOf(ms, d, m)         => SchemaDefinition.OneOf(ms.map(go), d, m)
      case SchemaDefinition.AnyOf(ms)               => SchemaDefinition.AnyOf(ms.map(go))
      case other                                    => other
    }
    go(schema)
  }

  private def isAllowedBodySchema(schema: SchemaDefinition, inlineBodies: Boolean): Boolean = schema match {
    case _: SchemaDefinition.Obj | _: SchemaDefinition.MapObj | _: SchemaDefinition.OneOf | _: SchemaDefinition.AnyOf
        if inlineBodies =>
      true
    case SchemaDefinition.Opt(innerSchema)          => isAllowedBodySchema(innerSchema, inlineBodies)
    case SchemaDefinition.Arr(innerSchema, _, _, _) => isAllowedBodySchema(innerSchema, inlineBodies)
    case other                                      => isAllowedBodySchemaStrict(other)
  }

  @tailrec
  private def isAllowedBodySchemaStrict(schema: SchemaDefinition): Boolean = schema match {
    case _: SchemaDefinition.Str                    => true
    case _: SchemaDefinition.Password               => true
    case _: SchemaDefinition.Email                  => true
    case _: SchemaDefinition.Base64Bytes            => true
    case _: SchemaDefinition.Int32                  => true
    case _: SchemaDefinition.Int64                  => true
    case _: SchemaDefinition.Num32                  => true
    case _: SchemaDefinition.Num64                  => true
    case _: SchemaDefinition.Bool                   => true
    case _: SchemaDefinition.Uuid                   => true
    case _: SchemaDefinition.Date                   => true
    case _: SchemaDefinition.DateTime               => true
    case SchemaDefinition.Opt(innerSchema)          => isAllowedBodySchemaStrict(innerSchema)
    case _: SchemaDefinition.Enum                   => true
    case _: SchemaDefinition.EnumLiterals           => true
    case _: SchemaDefinition.Const                  => true
    case SchemaDefinition.Arr(innerSchema, _, _, _) => isAllowedBodySchemaStrict(innerSchema)
    case _: SchemaDefinition.Ref                    => true
    case _: SchemaDefinition.Named                  => true
    case _: SchemaDefinition.Obj                    => false
    case _: SchemaDefinition.MapObj                 => false
    case _: SchemaDefinition.AllOf                  => false
    case _: SchemaDefinition.OneOf                  => false
    case _: SchemaDefinition.AnyOf                  => false
    case _: SchemaDefinition.Unknown                => false
  }

}
