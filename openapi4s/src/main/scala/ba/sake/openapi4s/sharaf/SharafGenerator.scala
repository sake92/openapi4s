package ba.sake.openapi4s
package sharaf

import com.typesafe.scalalogging.LazyLogging

import java.nio.file.Paths
import scala.meta._
import scala.meta.dialects.Scala34
import org.apache.commons.text.CaseUtils
import ba.sake.regenesca._
import ba.sake.openapi4s.exceptions.UnsupportedSchemaException
import ba.sake.openapi4s.tupson.TupsonModelGenerator
import ba.sake.openapi4s.validson.ValidsonUtils

class SharafGenerator(
    config: OpenApiWriter.Config,
    openApiDefinition: OpenApiDefinition,
    frameworkModelImports: List[Import]
) extends OpenApiGenerator
    with LazyLogging {

  override def generate(): Seq[GeneratedFileSource] = {
    val groupedByTag = PathDefinitions.groupByTagClassName(openApiDefinition.pathDefinitions.defs)
    groupedByTag.flatMap { case (tagClassName, pathDefinitions) =>
      generateControllerSources(tagClassName, pathDefinitions)
    }
  }.toList

  private def generateControllerSources(
      tagClassName: String,
      pathDefinitions: List[PathDefinition]
  ): List[GeneratedFileSource] = {
    val controllerName = tagClassName + "Controller"
    val controllerTypeName = Type.Name(controllerName)
    val pathParamEnums = scala.collection.mutable.LinkedHashMap.empty[String, (List[String], Type.Name)]
    def adhocPathParamEnum(values: List[String], paramName: String): Type.Name = {
      val baseName = SchemaUtils.generateEnumName("PP", paramName)
      pathParamEnums.get(baseName) match {
        case Some((existingValues, tpe)) if existingValues == values => tpe
        case Some(_)                                                 =>
          val tpe = Type.Name(baseName + pathParamEnums.size)
          pathParamEnums.put(tpe.value, (values, tpe))
          tpe
        case None =>
          val tpe = Type.Name(baseName)
          pathParamEnums.put(baseName, (values, tpe))
          tpe
      }
    }
    val casesnel = pathDefinitions.map { pathDef =>
      val pathSegmentPatterns = pathDef.pathSegments.map {
        case PathSegment.Literal(value)      => Lit.String(value)
        case PathSegment.Param(name, schema) =>
          extractEnumValues(schema) match {
            case Some(values) =>
              // ad hoc enums live in the controller's companion (imported below), so controllers don't clash
              val enumType = adhocPathParamEnum(values, name)
              p"param[${enumType}](${Pat.Var(ScalaIdents.patVarName(name))})"
            case None =>
              try {
                val tpe =
                  SchemaUtils.resolveType(
                    schema,
                    None,
                    None,
                    allowNullable = false,
                    s"${pathDef.method} '${pathDef.path}' path param",
                    fallbackAnyType = t"String"
                  )
                val paramName = Pat.Var(ScalaIdents.patVarName(name))
                if (tpe.structure == t"String".structure) paramName
                else p"param[${tpe}]($paramName)"
              } catch {
                case e: UnsupportedSchemaException =>
                  logger.warn(e.toString)
                  Pat.Var(ScalaIdents.patVarName(name))
              }
          }
      }
      val pathSegmentPatternsClause = Pat.ArgClause(pathSegmentPatterns)
      val methodExtractor = Term.Name(pathDef.method.toUpperCase)
      val queryParamStmts = Option
        .when(pathDef.queryParams.nonEmpty) {
          val (qpParams, adhocEnums) = pathDef.queryParams.flatMap { qp =>
            val adhocEnumOpt = Option.when(qp.schema.isInstanceOf[SchemaDefinition.Enum]) {
              val adhocEnumName = SchemaUtils.generateEnumName("QP", qp.name)
              val adhocEnumType = Type.Name(adhocEnumName)
              val enumCaseDefs = Defn.RepeatedEnumCase(
                List.empty,
                qp.schema.asInstanceOf[SchemaDefinition.Enum].values.map { enumDefCaseValue =>
                  ScalaIdents.termName(enumDefCaseValue)
                }
              )
              q"""enum ${adhocEnumType} derives QueryStringRW {
                    ${enumCaseDefs}
                }"""
            }
            val qpName = ScalaIdents.termName(qp.name)
            try {
              val tpe = SchemaUtils.resolveType(
                qp.schema,
                Some(qp.name),
                Some("QP"),
                allowNullable = true,
                s"${pathDef.method} '${pathDef.path}' query param",
                fallbackAnyType = t"String"
              )
              val finalTpe = if (qp.required) tpe else t"Option[$tpe]"
              Some((param"${qpName}: ${finalTpe}", adhocEnumOpt))
            } catch {
              case e: UnsupportedSchemaException =>
                logger.warn(e.toString)
                None
            }
          }.unzip
          // validation
          // TODO figure out how to validate Option-al nicely
          val validatedQPs = pathDef.queryParams.filter(_.required).map(qp => (qp.name, qp.schema))
          val validatorStmts = ValidsonUtils.generateStms(t"QP", validatedQPs)
          adhocEnums.flatten ++
            List(q"case class QP(..${qpParams}) derives QueryStringRW") ++
            Option.when(validatorStmts.nonEmpty)(q""" object QP { ..${validatorStmts} } """).toList ++
            List(q"val qp = Request.current.queryParamsValidated[QP]")
        }
        .toList
        .flatten

      val reqBodyStmts = pathDef.reqBody.flatMap { body =>
        try {
          val tpe = BodyTypes.resolve(
            config,
            body.schema,
            s"${pathDef.method} '${pathDef.path}' req body",
            fallbackAnyType = t"Json"
          )
          // val finalTpe = if (body.required) tpe else t"Option[$tpe]"
          Some(q"val reqBody = Request.current.bodyJsonValidated[${tpe}]")
        } catch {
          case e: UnsupportedSchemaException =>
            logger.warn(e.toString)
            None
        }
      }.toList
      val resBodyExpr = pathDef.resBody
        .flatMap { body =>
          try {
            val tpe = BodyTypes.resolve(
              config,
              body.schema,
              s"${pathDef.method} '${pathDef.path}' res body",
              fallbackAnyType = t"Json"
            )
            val todoBody = Lit.String(s"TODO: return ${tpe}")
            Some(q"""Response.withStatus(StatusCode.NotImplemented).withBody(${todoBody})""")
          } catch {
            case e: UnsupportedSchemaException =>
              logger.warn(e.toString)
              None
          }
        }
        .getOrElse(q"Response.withStatus(StatusCode.NotImplemented)")
      val routeStmts = queryParamStmts ++ reqBodyStmts ++ List(resBodyExpr)
      val pathDefCase =
        p"""case ${methodExtractor} -> Path(..${pathSegmentPatternsClause}) =>
                { ..${routeStmts} }
        """
      pathDefCase
    }
    val adhocEnumStmts = pathParamEnums.values.map { case (values, tpe) =>
      val enumCaseDefs = Defn.RepeatedEnumCase(
        List.empty,
        values.map { enumDefCaseValue => ScalaIdents.termName(enumDefCaseValue) }
      )
      q"enum ${tpe} derives FromPathParam { ${enumCaseDefs} }"
    }.toList
    val companionStmts =
      Option.when(adhocEnumStmts.nonEmpty)(q"object ${Term.Name(controllerName)} { ..${adhocEnumStmts} }").toList
    val pkg = generatePkgSelect(s"${config.basePackage}.controllers")
    val imports = List[Import](
      q"import java.time.*",
      q"import java.util.UUID",
      q"import sttp.model.StatusCode",
      q"import ba.sake.querson.QueryStringRW",
      q"import ba.sake.validson.Validator",
      q"import ba.sake.sharaf.*, routing.*"
    ) ++ frameworkModelImports ++ List(GenerationImports.modelWildcardImport(config.basePackage)) ++
      Option.when(companionStmts.nonEmpty)(q"import ${Term.Name(controllerName)}.*").toList
    List(
      GeneratedFileSource(
        Paths.get(s"controllers/${controllerName}.scala"),
        source"""
        // generated with OpenApi4s
        package ${pkg} {
            ..${imports}
            ..${companionStmts}

            class ${controllerTypeName} {
                def routes = Routes{ ..case ${casesnel} }
            }
        }
        """
      )
    )
  }

  private def generatePkgSelect(pkg: String) = {
    val packageComponents = pkg.split("\\.").toList
    val firstSelect = q"${Term.Name(packageComponents(0))}.${Term.Name(packageComponents(1))}"
    packageComponents.tail.tail.foldLeft(firstSelect) { (a, b) =>
      q"${a}.${Term.Name(b)}"
    }
  }

  private def extractEnumValues(schema: SchemaDefinition): Option[List[String]] = schema match {
    case SchemaDefinition.Enum(values, _)                       => Some(values)
    case SchemaDefinition.Opt(SchemaDefinition.Enum(values, _)) => Some(values)
    case _                                                      => None
  }

}
