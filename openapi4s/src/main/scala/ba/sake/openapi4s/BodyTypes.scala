package ba.sake.openapi4s

import scala.meta._
import ba.sake.openapi4s.tupson.TupsonTypeResolver

/** Resolves the Scala type of a request/response body for the configured model backend. Tupson renders inline objects
  * as named tuples (and unions as union types), other backends support only named schemas.
  */
private[openapi4s] object BodyTypes {

  /** @throws exceptions.UnsupportedSchemaException if the body has no Scala type for this backend */
  def resolve(config: OpenApiWriter.Config, schema: SchemaDefinition, context: String, fallbackAnyType: Type): Type =
    if (ModelBackendId.fromString(config.models) == ModelBackendId.Tupson)
      TupsonTypeResolver.resolveType(schema, None, None, allowNullable = true, context, fallbackAnyType = t"Json")
    else
      SchemaUtils.resolveType(schema, None, None, allowNullable = true, context, fallbackAnyType)
}
