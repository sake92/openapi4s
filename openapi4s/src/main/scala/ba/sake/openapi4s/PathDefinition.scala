package ba.sake.openapi4s

case class PathDefinitions(
    defs: List[PathDefinition]
)

case class PathDefinition(
    method: String,
    path: String,
    pathSegments: List[PathSegment],
    queryParams: List[QueryParam],
    headerParams: List[HeaderParam],
    reqBody: Option[ReqBodyDefinition],
    resBody: Option[ResBodyDefinition],
    tags: List[String],
    summary: String,
    description: String,
    operationId: String
) {
  def getTag: String =
    tags.headOption.getOrElse("Default")
}

sealed abstract class PathSegment
object PathSegment {
  case class Literal(value: String) extends PathSegment
  case class Param(name: String, schema: SchemaDefinition) extends PathSegment
}

case class QueryParam(name: String, schema: SchemaDefinition, required: Boolean)

case class HeaderParam(name: String, schema: SchemaDefinition, required: Boolean)

case class ReqBodyDefinition(schema: SchemaDefinition, required: Boolean)

case class ResBodyDefinition(schema: SchemaDefinition)

object PathDefinitions {

  /** Groups operations by the class name their tag becomes, so tags differing only in case (e.g. `deals` and `Deals`)
    * end up in one generated class instead of two classes with the same file name. Keys are the camel-cased tags.
    */
  def groupByTagClassName(defs: List[PathDefinition]): Map[String, List[PathDefinition]] =
    defs.groupBy(d => tagClassName(d.getTag))

  /** The class name prefix a tag becomes, e.g. `pet_store` -> `PetStore`. */
  def tagClassName(tag: String): String =
    org.apache.commons.text.CaseUtils.toCamelCase(tag, true, '_')
}
