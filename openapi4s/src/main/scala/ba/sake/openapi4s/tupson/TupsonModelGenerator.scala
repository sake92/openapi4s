package ba.sake.openapi4s
package tupson

import com.typesafe.scalalogging.LazyLogging

import java.nio.file.Paths
import scala.meta._
import scala.meta.dialects.Scala34
import ba.sake.regenesca._
import ba.sake.openapi4s.exceptions.UnsupportedSchemaException
import ba.sake.openapi4s.validson.ValidsonUtils

class TupsonModelGenerator(config: OpenApiWriter.Config, openApiDefinition: OpenApiDefinition)
    extends OpenApiGenerator
    with LazyLogging {

  // keep track of done schemas (to avoid generating a subtype multiple times)
  private var generatedNamedSchemas = Set.empty[String]

  override def generate(): Seq[GeneratedFileSource] = {
    val modelsPkg = generatePkgSelect(s"${config.basePackage}.models")
    val generatedFileNames = scala.collection.mutable.Set.empty[String]
    val modelFileSources = openApiDefinition.namedSchemaDefinitions.defs.flatMap { namedSchemaDef =>
      val namedSchemaName = namedSchemaDef.name.capitalize
      if (!generatedFileNames.add(namedSchemaName)) {
        logger.warn(s"Duplicate model file name '${namedSchemaName}'. Skipping the model.")
        None
      } else {
        val modelSources = generateModelSources(namedSchemaDef, None)
        val referencedNames = modelSources
          .flatMap(_.collect {
            case Type.Name(name) => name
            case Term.Name(name) => name
          })
          .toSet
        val importCandidates = List(
          Set("LocalDate") -> q"import java.time.LocalDate",
          Set("Instant") -> q"import java.time.Instant",
          Set("UUID") -> q"import java.util.UUID",
          Set("JsonRW", "discriminator", "Json", "fallback", "other") -> q"import ba.sake.tupson.*",
          Set("Validator") -> q"import ba.sake.validson.Validator",
          Set("QueryStringRW") -> q"import ba.sake.querson.QueryStringRW",
          Set("FromPathParam") -> q"import ba.sake.sharaf.routing.FromPathParam"
        )
        val modelImports = importCandidates.collect {
          case (names, statement) if names.exists(referencedNames.contains) => statement
        }
        val allStmts = modelImports ++ modelSources
        Option.when(modelSources.nonEmpty) {
          GeneratedFileSource(
            Paths.get(s"models/${namedSchemaName}.scala"),
            source"""
              // generated with OpenApi4s
              package ${modelsPkg} { ..${allStmts} }
            """
          )
        }
      }
    }
    modelFileSources
  }

  def generateModelSources(namedSchemaDef: SchemaDefinition.Named, superType: Option[Type]): List[Stat] = {
    val namedSchemaName = namedSchemaDef.name.capitalize
    if (generatedNamedSchemas(namedSchemaName)) return List.empty
    val typeName = ScalaIdents.typeName(namedSchemaName)
    val termName = ScalaIdents.termName(namedSchemaName)
    val normalized = SchemaNormalizer.normalize(
      namedSchemaDef.schema,
      openApiDefinition.namedSchemaDefinitions.defs.map(d => d.name -> d.schema).toMap,
      namedSchemaName
    )
    val generatedModelSources = normalized match {
      case obj: SchemaDefinition.Obj =>
        val params = obj.properties.flatMap { property =>
          val propertyTpeOpt =
            try {
              Some(
                TupsonTypeResolver.propertyType(
                  property,
                  Some(namedSchemaName),
                  context = s"${namedSchemaName}.${property.name}",
                  fallbackAnyType = t"Json"
                )
              )
            } catch {
              case e: UnsupportedSchemaException =>
                logger.warn(e.toString)
                None
            }
          propertyTpeOpt.map { propertyTpe =>
            // an invalid schema default fails generation instead of dropping the field
            TupsonModelDefaults.propertyDefault(property, propertyTpe) match {
              case Some(default) => param"${ScalaIdents.termName(property.name)}: ${propertyTpe} = ${default}"
              case None          => param"${ScalaIdents.termName(property.name)}: ${propertyTpe}"
            }
          }
        }

        // unknown keys allowed by `additionalProperties` survive a read/write round trip
        val otherParam = Option.when(obj.additionalProperties) {
          val takenNames = obj.properties.map(p => ScalaIdents.termName(p.name).value).toSet
          val otherName = Iterator
            .iterate("additionalProperties")("_" + _)
            .find(name => !takenNames(name))
            .get
          param"@other ${Term.Name(otherName)}: Map[String, Json] = Map.empty"
        }
        // fields without a default first, so a model can be built positionally from just the values it needs
        val (withDefault, withoutDefault) = (params ++ otherParam).partition(_.default.isDefined)
        val allParams = withoutDefault ++ withDefault

        // validation, only with `--validation validson` so the models don't need validson otherwise
        val validatorStmts =
          if (config.validation == "validson")
            ValidsonUtils.generateStms(typeName, obj.properties.map(p => (p.name, p.schema)))
          else List.empty
        val classDefinition = superType match {
          case Some(st) =>
            val extendsInit = init"${st}()"
            q""" case class ${typeName}( ..${Term.ParamClause(allParams)} ) extends ${extendsInit}"""
          case None => q""" case class ${typeName}( ..${Term.ParamClause(allParams)} ) derives JsonRW """
        }
        val modelDefStats = List(classDefinition) ++
          Option.when(validatorStmts.nonEmpty)(q""" object ${termName} { ..${validatorStmts} } """).toList

        modelDefStats
      case enumDef: SchemaDefinition.Enum =>
        val caseNames = enumDef.values.map(ScalaIdents.termName)
        val enumCaseDefs = Defn.RepeatedEnumCase(List.empty, caseNames)
        // with `--enumFallback`, values added to the spec later parse as this case
        val fallbackCaseDefs = Option
          .when(config.enumFallback) {
            val name = TupsonModelGenerator.freeName("Unknown", caseNames.map(_.value).toSet)
            Defn.EnumCase(
              List(Mod.Annot(init"fallback")),
              Term.Name(name),
              Type.ParamClause(Nil),
              Ctor.Primary(Nil, Name.Anonymous(), Nil),
              Nil
            )
          }
          .toList
        val enumStats = enumCaseDefs :: fallbackCaseDefs
        List(
          if (config.framework == "sharaf")
            // so Sharaf can take them directly as query and path params
            q"""enum ${typeName} derives JsonRW, QueryStringRW, FromPathParam { ..${enumStats} } """
          else q"""enum ${typeName} derives JsonRW { ..${enumStats} } """
        )
      case oneOfSchema: SchemaDefinition.OneOf if oneOfSchema.discriminatorPropertyName.isDefined =>
        val oneOfCases = oneOfSchema.schemas.flatMap {
          case SchemaDefinition.Ref(refName) =>
            openApiDefinition.namedSchemaDefinitions.defs.find(_.name == refName) match {
              case Some(referencedNamedSchema) => generateModelSources(referencedNamedSchema, Some(typeName))
              case None                        =>
                logger.warn(s"Non-existing sub-schema type: '${refName}' [${namedSchemaName}]")
                None
            }
          case other =>
            logger.warn(s"Unsupported oneOf sub-schema type: '${other.getClass}' [${namedSchemaName}]")
            None
        }
        // subtypes are generated at package level, so that they can be referenced
        // by other schemas too (e.g. union type aliases)
        if (oneOfCases.isEmpty) {
          logger.warn(s"OneOf without supported sub-schemas at '${namedSchemaName}'. Skipping the model.")
          List.empty
        } else {
          val discriminatorName = oneOfSchema.discriminatorPropertyName.get
          List(
            q"""
            @discriminator(${Lit.String(discriminatorName)})
            sealed trait ${typeName} derives JsonRW
            """
          ) ++ oneOfCases ++ Option.when(config.enumFallback)(fallbackSubtype(typeName, discriminatorName)).toList
        }
      case aliasSchema: NameableSchemaDefinition if isTypeAliasSchema(aliasSchema) =>
        // named enums with raw values, consts, maps, ad hoc unions -> type aliases
        List(q"type ${typeName} = ${TupsonTypeResolver
            .resolveType(aliasSchema, None, None, allowNullable = true, namedSchemaName, t"Json")}")
      case allOfSchema: SchemaDefinition.AllOf =>
        val allOfCases: List[SchemaDefinition] = allOfSchema.schemas.flatMap {
          case SchemaDefinition.Ref(refName) =>
            openApiDefinition.namedSchemaDefinitions.defs.find(_.name == refName).map(_.schema)
          case obj: SchemaDefinition.Obj => Some(obj)
          case other                     =>
            logger.warn(s"Unsupported allOf sub-schema type: '${other.getClass}' [${namedSchemaName}]")
            None
        }
        val mergedSchemasProps: List[SchemaProperty] = allOfCases
          .flatMap {
            case SchemaDefinition.Obj(props, _) => props
            case other                          =>
              logger.warn(s"Unsupported allOf sub-schema type: '${other.getClass}' [${namedSchemaName}]")
              List.empty
          }
          .foldLeft(List.empty[SchemaProperty]) { (acc, p) =>
            if (acc.exists(_.name == p.name)) {
              logger.warn(
                s"Duplicate property '${p.name}' after allOf merge [${namedSchemaName}]. Keeping the first occurrence."
              )
              acc
            } else acc :+ p
          }

        generateModelSources(
          SchemaDefinition.Named(
            namedSchemaName,
            SchemaDefinition.Obj(
              mergedSchemasProps,
              additionalProperties = allOfCases.exists {
                case obj: SchemaDefinition.Obj => obj.additionalProperties
                case _                         => false
              }
            )
          ),
          superType
        )
      case _: SchemaDefinition.Arr =>
        // TODO type alias ???
        List.empty
      case other =>
        logger.warn(s"Unsupported named schema type for tupson: '${other.getClass.getSimpleName}' [${namedSchemaName}]")
        List.empty
    }
    generatedNamedSchemas += namedSchemaName
    generatedModelSources
  }

  /** Keeps an unknown subtype: its discriminator value and the rest of the object, so it is written back unchanged. */
  private def fallbackSubtype(typeName: Type.Name, discriminatorName: String): Stat = {
    val schemaNames = openApiDefinition.namedSchemaDefinitions.defs.map(_.name.capitalize).toSet
    val fallbackName = Type.Name(TupsonModelGenerator.freeName(s"Unknown${typeName.value}", schemaNames))
    val discriminatorParam = ScalaIdents.termName(discriminatorName)
    val restParam = Term.Name(TupsonModelGenerator.freeName("rest", Set(discriminatorParam.value)))
    val extendsInit = init"${typeName}()"
    q"""@fallback case class ${fallbackName}(${discriminatorParam}: String, @other ${restParam}: Map[String, Json]) extends ${extendsInit}"""
  }

  private def isTypeAliasSchema(s: NameableSchemaDefinition): Boolean = s match {
    case _: SchemaDefinition.EnumLiterals => true
    case _: SchemaDefinition.Const        => true
    case _: SchemaDefinition.MapObj       => true
    case _: SchemaDefinition.OneOf        => true // without discriminator
    case _: SchemaDefinition.AnyOf        => true
    case _                                => false
  }

  private def generatePkgSelect(pkg: String) = {
    val packageComponents = pkg.split("\\.").toList
    val firstSelect = q"${Term.Name(packageComponents(0))}.${Term.Name(packageComponents(1))}"
    packageComponents.tail.tail.foldLeft(firstSelect) { (a, b) =>
      q"${a}.${Term.Name(b)}"
    }
  }
}

object TupsonModelGenerator {

  /** `base`, or `base` with the first free numeric suffix when `base` is taken. */
  private[openapi4s] def freeName(base: String, taken: Set[String]): String =
    Iterator.from(1).map(i => if (i == 1) base else s"$base$i").find(n => !taken.contains(n)).get
}
