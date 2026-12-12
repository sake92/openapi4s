package ba.sake.openapi4s
package tupson

import scala.meta._
import scala.meta.dialects.Scala34
import ba.sake.openapi4s.exceptions.UnsupportedSchemaException

/** Constructor defaults, so a model can be built without naming every field. */
private[openapi4s] object TupsonModelDefaults {

  /** A key that may be left out defaults to `Patch.Keep`, even with a schema `default`: writing the default would
    * overwrite the server's value, e.g. in an update request. A required nullable scalar uses its schema default,
    * otherwise `None`. A required collection or map defaults to empty.
    */
  def propertyDefault(property: SchemaProperty, propertyType: Type): Option[Term] =
    if (property.required) optionalDefault(property.valueSchema).orElse(emptyDefault(propertyType))
    else Some(q"Patch.Keep")

  private def emptyDefault(tpe: Type): Option[Term] = tpe match {
    case Type.Apply.After_4_6_0(Type.Name("Option"), _) => Some(q"None")
    case Type.Apply.After_4_6_0(Type.Name("Seq"), _)    => Some(q"Seq.empty")
    case Type.Apply.After_4_6_0(Type.Name("Set"), _)    => Some(q"Set.empty")
    case Type.Apply.After_4_6_0(Type.Name("Map"), _)    => Some(q"Map.empty")
    case _                                              => None
  }

  def optionalDefault(schema: SchemaDefinition): Option[Term] = schema match {
    case SchemaDefinition.Opt(inner) => scalarDefault(inner).map(default => q"Some($default)")
    case _                           => None
  }

  /** The schema `default` of a scalar as a Scala literal, e.g. `20L` for an `int64` with `default: 20`. */
  def scalarDefault(schema: SchemaDefinition): Option[Term] = schema match {
    case SchemaDefinition.Int32(Some(value), _, _)  => Some(Lit.Int(integerDefault(value, "Int32").intValueExact()))
    case SchemaDefinition.Int64(Some(value), _, _)  => Some(Lit.Long(integerDefault(value, "Int64").longValueExact()))
    case SchemaDefinition.Num32(Some(value), _, _)  => Some(Lit.Float(value.toFloat))
    case SchemaDefinition.Num64(Some(value), _, _)  => Some(Lit.Double(value.toDouble))
    case SchemaDefinition.Str(Some(value), _, _, _) => Some(Lit.String(value))
    case SchemaDefinition.Bool(Some(value))         => Some(Lit.Boolean(value.toBoolean))
    case _                                          => None
  }

  private def integerDefault(value: String, target: String): java.math.BigInteger = {
    try {
      val integer = new java.math.BigDecimal(value).toBigIntegerExact
      if (target == "Int32") integer.intValueExact() else integer.longValueExact()
      integer
    } catch {
      case _: NumberFormatException | _: ArithmeticException =>
        throw new UnsupportedSchemaException(s"Invalid $target default '$value': expected a whole number in range")
    }
  }
}
