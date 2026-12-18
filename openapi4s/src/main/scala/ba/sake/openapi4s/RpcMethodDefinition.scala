package ba.sake.openapi4s

/** A JSON-RPC method from an OpenRPC document.
  *
  * @param name
  *   the method name on the wire, e.g. `list_pets` or `tasks/list`
  * @param params
  *   in spec order, which is also their position when sent by position
  */
case class RpcMethodDefinition(
    name: String,
    params: List[RpcParamDefinition],
    result: RpcResultDefinition,
    paramStructure: RpcParamStructure,
    tags: List[String],
    summary: String,
    description: String
) {
  def getTag: String =
    tags.headOption.getOrElse("Default")
}

case class RpcParamDefinition(name: String, schema: SchemaDefinition, required: Boolean)

sealed abstract class RpcResultDefinition
object RpcResultDefinition {

  /** No `result` in the spec: a notification, which gets no response. */
  case object Notification extends RpcResultDefinition

  /** A result whose schema is `null`: the call answers, but with nothing. */
  case object Null extends RpcResultDefinition

  case class Value(schema: SchemaDefinition) extends RpcResultDefinition
}

sealed abstract class RpcParamStructure
object RpcParamStructure {
  case object ByName extends RpcParamStructure
  case object ByPosition extends RpcParamStructure
  case object Either extends RpcParamStructure

  def fromString(s: String): RpcParamStructure = s match {
    case "by-name"     => ByName
    case "by-position" => ByPosition
    case _             => Either
  }
}

/** An error declared in the spec, by a method or in `components.errors`. */
case class RpcErrorDefinition(code: Int, message: String)

object RpcMethodDefinitions {

  /** Groups methods by the class name their tag becomes, like [[PathDefinitions.groupByTagClassName]]. */
  def groupByTagClassName(defs: List[RpcMethodDefinition]): Map[String, List[RpcMethodDefinition]] =
    defs.groupBy(d => PathDefinitions.tagClassName(d.getTag))
}
