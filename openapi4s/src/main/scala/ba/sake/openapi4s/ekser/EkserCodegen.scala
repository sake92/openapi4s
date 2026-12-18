package ba.sake.openapi4s
package ekser

import com.typesafe.scalalogging.LazyLogging

import java.nio.file.Paths
import scala.collection.mutable
import scala.meta._
import scala.meta.dialects.Scala34
import ba.sake.regenesca.GeneratedFileSource
import ba.sake.openapi4s.exceptions.UnsupportedSchemaException
import ba.sake.openapi4s.tupson.{TupsonModelDefaults, TupsonTypeResolver}

/** What the Ekser server and client generators share. */
private[openapi4s] object EkserCodegen extends LazyLogging {

  /** The Scala type of a param or result. Tupson renders inline objects as named tuples and enums as literal unions, so
    * every schema has a type; one it can't render falls back to `Json`.
    */
  def resolveType(schema: SchemaDefinition, context: String): Type =
    try TupsonTypeResolver.resolveType(schema, None, None, allowNullable = true, context, fallbackAnyType = t"Json")
    catch {
      case e: UnsupportedSchemaException =>
        logger.warn(e.toString)
        t"Json"
    }

  def resultType(method: RpcMethodDefinition): Type = method.result match {
    case RpcResultDefinition.Value(schema) => resolveType(schema, s"method '${method.name}' result")
    case _                                 => t"Unit"
  }

  def paramType(method: RpcMethodDefinition, param: RpcParamDefinition): Type =
    resolveType(param.schema, s"method '${method.name}' param '${param.name}'")

  def isOption(tpe: Type): Boolean = tpe match {
    case Type.Apply.After_4_6_0(Type.Name("Option"), _) => true
    case _                                              => false
  }

  /** `Seq.empty` or `Set.empty` for a collection type. */
  def emptyCollection(tpe: Type): Option[Term] = tpe match {
    case Type.Apply.After_4_6_0(Type.Name("Seq"), _) => Some(q"Seq.empty")
    case Type.Apply.After_4_6_0(Type.Name("Set"), _) => Some(q"Set.empty")
    case _                                           => None
  }

  /** The schema `default` of an optional param, e.g. `20` or an enum value `"asc"`. */
  def paramDefault(schema: SchemaDefinition): Option[Term] = schema match {
    case SchemaDefinition.Enum(values, Some(default)) if values.contains(default) => Some(Lit.String(default))
    case other => TupsonModelDefaults.scalarDefault(other)
  }

  /** A camelCase method name for a wire name, e.g. `list_pets`, `tasks/list` and `pet.get` become `listPets`,
    * `tasksList` and `petGet`.
    */
  def methodName(wireName: String): String = {
    val words = wireName.split("[^a-zA-Z0-9]+").toList.filter(_.nonEmpty)
    val camel = words match {
      case Nil          => ""
      case head :: tail => head.head.toLower + head.tail + tail.map(_.capitalize).mkString
    }
    if (camel.isEmpty || camel.head.isDigit) s"call${camel.capitalize}" else camel
  }

  def uniqueName(base: String, taken: mutable.Set[String]): String =
    if (taken.add(base)) base
    else {
      val name = Iterator.from(2).map(i => s"$base$i").find(n => !taken.contains(n)).get
      taken += name
      name
    }

  /** The spec's errors as constants, e.g. `val petsBusy: RpcError = RpcError(100, "pets busy")`. */
  def errorsSource(config: OpenApiWriter.Config, subPackage: String, errors: List[RpcErrorDefinition]) =
    Option.when(errors.nonEmpty) {
      val taken = mutable.Set.empty[String]
      val vals = errors.map { error =>
        val base = methodName(error.message) match {
          case name if name.startsWith("call") || !ScalaIdents.isValid(name) => s"error${error.code.abs}"
          case name                                                          => name
        }
        val name = Pat.Var(Term.Name(uniqueName(base, taken)))
        q"val $name: RpcError = RpcError(${Lit.Int(error.code)}, ${Lit.String(error.message)})"
      }
      GeneratedFileSource(
        Paths.get(s"$subPackage/Errors.scala"),
        source"""
        // generated with OpenApi4s
        package ${pkgSelect(s"${config.basePackage}.$subPackage")} {
            import ba.sake.ekser.RpcError
            object Errors { ..$vals }
        }
        """
      )
    }

  /** The models are imported only when `methods` use one: a spec, or a tag, may have none, and then there's no `models`
    * package.
    */
  def imports(config: OpenApiWriter.Config, methods: List[RpcMethodDefinition]): List[Import] = {
    val usesModels = methods.exists { method =>
      val schemas = method.params.map(_.schema) ++ (method.result match {
        case RpcResultDefinition.Value(schema) => List(schema)
        case _                                 => List.empty
      })
      schemas.exists(schema => ModelReachability.refNames(schema).nonEmpty)
    }
    List(
      q"import java.time.*",
      q"import java.util.UUID",
      q"import ba.sake.tupson.{given, *}",
      q"import ba.sake.ekser.*"
    ) ++ Option.when(usesModels)(GenerationImports.modelWildcardImport(config.basePackage)).toList
  }

  def pkgSelect(pkg: String): Term.Ref =
    pkg.split("\\.").toList.map(Term.Name(_)).reduceLeft[Term.Ref](Term.Select(_, _))
}
