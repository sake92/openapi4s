package ba.sake.openapi4s
package tupson

import com.typesafe.scalalogging.LazyLogging

import scala.meta._
import scala.meta.dialects.Scala34
import ba.sake.openapi4s.exceptions.UnsupportedSchemaException

object TupsonTypeResolver extends LazyLogging {

  def resolveType(
      schemaDef: SchemaDefinition,
      propertyName: Option[String],
      parentTypeName: Option[String],
      allowNullable: Boolean,
      context: String,
      fallbackAnyType: Type
  ): Type = schemaDef match {
    case SchemaDefinition.Opt(tpe) =>
      val core = resolveType(tpe, propertyName, parentTypeName, allowNullable = allowNullable, context, fallbackAnyType)
      // a union of nullable members is already an Option, and nested Options mean nothing in JSON
      val alreadyOptional = core match {
        case Type.Apply.After_4_6_0(Type.Name("Option"), _) => true
        case _                                              => false
      }
      if (allowNullable && !alreadyOptional) t"Option[$core]" else core
    case arr: SchemaDefinition.Arr =>
      val core =
        resolveType(arr.schema, propertyName, parentTypeName, allowNullable = allowNullable, context, fallbackAnyType)
      if (arr.uniqueItems) t"Set[$core]" else t"Seq[$core]"
    case obj: SchemaDefinition.Obj               => namedTupleType(obj, context, fallbackAnyType)
    case e: SchemaDefinition.Enum                => literalUnionType(e.values.map(v => Lit.String(v): Lit))
    case e: SchemaDefinition.EnumLiterals        => literalUnionType(e.values.map(toLit))
    case c: SchemaDefinition.Const               => toLit(c.value)
    case oneOf: SchemaDefinition.OneOf           => unionType(oneOf.schemas, context, fallbackAnyType)
    case SchemaDefinition.AnyOf(schemas)         => unionType(schemas, context, fallbackAnyType)
    case SchemaDefinition.MapObj(valueSchemaOpt) =>
      valueSchemaOpt match {
        case Some(vs) =>
          t"Map[String, ${resolveType(vs, propertyName, parentTypeName, allowNullable = allowNullable, context, fallbackAnyType)}]"
        case None => t"Map[String, ${fallbackAnyType}]"
      }
    case other =>
      SchemaUtils.resolveType(other, propertyName, parentTypeName, allowNullable, context, fallbackAnyType)
  }

  /** A key that may be left out is a `Patch`, so an unset field is omitted instead of written as `null`. A nullable
    * value is an `Option` inside it, e.g. `Patch[Option[String]]`.
    */
  def propertyType(
      property: SchemaProperty,
      parentTypeName: Option[String],
      context: String,
      fallbackAnyType: Type
  ): Type = {
    val valueType =
      resolveType(
        property.valueSchema,
        Some(property.name),
        parentTypeName,
        allowNullable = true,
        context,
        fallbackAnyType
      )
    if (property.required) valueType else t"Patch[$valueType]"
  }

  // _1, _2... are reserved for tuple elements; an empty name or one with a backtick can't be backticked
  private def isInvalidNamedTupleField(name: String): Boolean =
    name.isEmpty || name.contains('`') || name.matches("_[0-9]+")

  private def namedTupleType(obj: SchemaDefinition.Obj, context: String, fallbackAnyType: Type): Type = {
    val invalidName = obj.properties.find(p => isInvalidNamedTupleField(p.name))
    if (obj.properties.isEmpty || invalidName.isDefined) {
      val reason = invalidName.map(p => s"invalid field name '${p.name}'").getOrElse("no fields")
      logger.warn(
        s"Cannot render anonymous object as named tuple ($reason) [$context]. Falling back to ${fallbackAnyType.syntax}"
      )
      fallbackAnyType
    } else {
      val typedParams = obj.properties.map { p =>
        Type.TypedParam(
          // TypedParam names are not auto-backticked by the syntax printer, so sanitize explicitly;
          // tupson reads and writes the original key, e.g. `foo-bar`
          Type.Name(ScalaIdents.sanitize(p.name)),
          propertyType(p, None, s"$context.${p.name}", fallbackAnyType),
          Nil
        )
      }
      Type.Tuple(typedParams)
    }
  }

  private def toLit(l: EnumLiteral): Lit = l match {
    case EnumLiteral.StrValue(v)  => Lit.String(v)
    case EnumLiteral.IntValue(v)  => Lit.Int(v)
    case EnumLiteral.LongValue(v) => Lit.Long(v)
    case EnumLiteral.NumValue(v)  => Lit.Double(v)
    case EnumLiteral.BoolValue(v) => Lit.Boolean(v)
  }

  private def literalUnionType(lits: List[Lit]): Type =
    lits.reduceLeft[Type] { (acc, lit) => t"$acc | $lit" }

  private def unionType(schemas: List[SchemaDefinition], context: String, fallbackAnyType: Type): Type =
    // Option[A] | Option[B] can't be told apart at runtime, so nullability goes outside: Option[A | B]
    if (schemas.size > 1 && schemas.exists(_.isInstanceOf[SchemaDefinition.Opt])) {
      val core = unionType(schemas.map(SchemaUtils.unwrapOpt), context, fallbackAnyType)
      if (core.structure == fallbackAnyType.structure) core else t"Option[$core]"
    } else
      schemas match {
        case Nil      => fallbackAnyType
        case h :: Nil => resolveType(h, None, None, allowNullable = true, context, fallbackAnyType)
        case multiple =>
          val resolved = multiple.flatMap { s =>
            try Some(resolveType(s, None, None, allowNullable = true, context, fallbackAnyType))
            catch {
              case e: UnsupportedSchemaException =>
                logger.warn(
                  s"Unsupported union member [${context}]: ${e.getMessage}. Falling back to ${fallbackAnyType.syntax}"
                )
                None
            }
          }
          // generics and (named) tuples are erased, so tupson cannot tell e.g. Seq[A] | Seq[B] apart at runtime
          val erasedHeads = resolved.collect {
            case Type.Tuple(_)                           => "Tuple"
            case Type.Apply.After_4_6_0(Type.Name(n), _) => n
          }
          val clashingHeads = erasedHeads.diff(erasedHeads.distinct).distinct
          resolved match {
            case Nil                         => fallbackAnyType
            case h :: Nil                    => h
            case _ if clashingHeads.nonEmpty =>
              logger.warn(
                s"Union members erase to the same runtime type (${clashingHeads.mkString(", ")}) " +
                  s"and cannot be told apart [${context}]. Falling back to ${fallbackAnyType.syntax}"
              )
              fallbackAnyType
            case many =>
              many.reduceLeft[Type] { (acc, tpe) => t"$acc | $tpe" }
          }
      }
}
