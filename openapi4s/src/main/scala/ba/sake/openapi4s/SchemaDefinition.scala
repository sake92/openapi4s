package ba.sake.openapi4s

case class NamedSchemaDefinitions(
    defs: Seq[SchemaDefinition.Named]
)

sealed abstract class SchemaDefinition

trait NameableSchemaDefinition extends SchemaDefinition // marker trait

object SchemaDefinition {
  case class Str(default: Option[String], minLength: Option[Int], maxLength: Option[Int], pattern: Option[String])
      extends SchemaDefinition
  case class Password(default: Option[String], minLength: Option[Int], maxLength: Option[Int], pattern: Option[String])
      extends SchemaDefinition
  case class Email(default: Option[String], minLength: Option[Int], maxLength: Option[Int]) extends SchemaDefinition
  case class Base64Bytes(default: Option[String]) extends SchemaDefinition
  case class Int32(default: Option[String], maximum: Option[Int], minimum: Option[Int]) extends SchemaDefinition
  case class Int64(default: Option[String], maximum: Option[Long], minimum: Option[Long]) extends SchemaDefinition
  case class Num32(default: Option[String], maximum: Option[Float], minimum: Option[Float]) extends SchemaDefinition
  case class Num64(default: Option[String], maximum: Option[Double], minimum: Option[Double]) extends SchemaDefinition
  case class Bool(default: Option[String]) extends SchemaDefinition
  case class Uuid(default: Option[String]) extends SchemaDefinition
  case class Date(default: Option[String]) extends SchemaDefinition
  case class DateTime(default: Option[String]) extends SchemaDefinition
  case class Opt(schema: SchemaDefinition) extends SchemaDefinition
  case class Ref(name: String) extends SchemaDefinition

  /** @param additionalProperties
    *   the schema declares `additionalProperties` (other than `false`) next to its named properties
    */
  case class Obj(properties: List[SchemaProperty], additionalProperties: Boolean = false)
      extends NameableSchemaDefinition
  case class Enum(values: List[String], default: Option[String]) extends NameableSchemaDefinition
  case class EnumLiterals(values: List[EnumLiteral], default: Option[String]) extends NameableSchemaDefinition
  case class Const(value: EnumLiteral, default: Option[String]) extends NameableSchemaDefinition
  case class Arr(schema: SchemaDefinition, minItems: Option[Int], maxItems: Option[Int], uniqueItems: Boolean)
      extends NameableSchemaDefinition
  case class OneOf(
      schemas: List[SchemaDefinition],
      discriminatorPropertyName: Option[String],
      discriminatorMapping: Map[String, String] = Map.empty
  ) extends NameableSchemaDefinition
  case class AnyOf(schemas: List[SchemaDefinition]) extends NameableSchemaDefinition
  case class AllOf(schemas: List[SchemaDefinition]) extends NameableSchemaDefinition
  case class MapObj(valueSchema: Option[SchemaDefinition]) extends NameableSchemaDefinition

  // invented here
  case class Named(name: String, schema: NameableSchemaDefinition) extends SchemaDefinition
  case class Unknown() extends SchemaDefinition

  /** Represents a schema that may be absent or null. Nested optionality has no extra meaning in generated Scala. */
  def optional(schema: SchemaDefinition): SchemaDefinition = schema match {
    case optional: Opt => optional
    case other         => Opt(other)
  }
}

sealed abstract class EnumLiteral
object EnumLiteral {
  case class StrValue(value: String) extends EnumLiteral
  case class IntValue(value: Int) extends EnumLiteral
  case class LongValue(value: Long) extends EnumLiteral
  case class NumValue(value: Double) extends EnumLiteral
  case class BoolValue(value: Boolean) extends EnumLiteral
}

/** @param valueSchema
  *   the schema of the value when the key is present; it is an `Opt` only if the value itself is nullable
  * @param required
  *   whether the key must be present
  */
case class SchemaProperty(name: String, valueSchema: SchemaDefinition, required: Boolean = true) {

  /** The value schema, made optional when the key may be left out. Use it where absent and null mean the same. */
  def schema: SchemaDefinition = if (required) valueSchema else SchemaDefinition.optional(valueSchema)
}
