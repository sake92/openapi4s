package ba.sake.openapi4s
package ekser

import java.nio.file.Paths
import scala.meta._
import scala.meta.dialects.Scala34
import ba.sake.regenesca._

/** Generates [[https://github.com/sake92/ekser Ekser]] JSON-RPC servers, like the Sharaf generator does for HTTP: one
  * `servers/<Tag>Server` per OpenRPC tag with `def routes = RpcRoutes { ... }` and one `case` per method. A method's
  * params are decoded into a local `case class Params`, like Sharaf's `QP`; its body throws "not implemented" until
  * it's filled in. Run the routes with `RpcHandler(routes)`, or merge several with `RpcRoutes.merge`.
  */
class EkserServerGenerator(
    config: OpenApiWriter.Config,
    openApiDefinition: OpenApiDefinition
) extends OpenApiGenerator {

  override def generate(): Seq[GeneratedFileSource] = {
    val servers = RpcMethodDefinitions.groupByTagClassName(openApiDefinition.rpcMethodDefinitions).toList.map {
      case (tagClassName, methods) => serverSource(tagClassName, methods)
    }
    EkserCodegen.errorsSource(config, "servers", openApiDefinition.rpcErrors).toList ++ servers
  }

  private def serverSource(tagClassName: String, methods: List[RpcMethodDefinition]): GeneratedFileSource = {
    val serverName = tagClassName + "Server"
    val cases = methods.map(methodCase)
    GeneratedFileSource(
      Paths.get(s"servers/$serverName.scala"),
      source"""
      // generated with OpenApi4s
      package ${EkserCodegen.pkgSelect(s"${config.basePackage}.servers")} {
          ..${EkserCodegen.imports(config, methods)}

          class ${Type.Name(serverName)} {
              def routes = RpcRoutes { ..case $cases }
          }
      }
      """
    )
  }

  private def methodCase(method: RpcMethodDefinition): Case = {
    val paramStmts =
      if (method.params.isEmpty) List.empty
      else {
        val fields = method.params.map(paramField(method, _))
        List(
          q"case class Params(..$fields) derives JsonRW",
          q"val params = RpcContext.current.paramsAs[Params]"
        )
      }
    val todo = method.result match {
      case RpcResultDefinition.Notification => "TODO: handle the notification"
      case RpcResultDefinition.Null         => "TODO: return null"
      case RpcResultDefinition.Value(_)     => s"TODO: return ${EkserCodegen.resultType(method).syntax}"
    }
    val stmts = paramStmts :+ q"throw RpcException(RpcError.notImplemented(${Lit.String(todo)}))"
    p"""case ${Lit.String(method.name)} =>
          { ..$stmts }
    """
  }

  /** A field named exactly like the param, since `paramsAs` matches field names to param names on the wire. A param
    * that may be left out gets a default: its schema `default`, an empty collection or `None`.
    */
  private def paramField(method: RpcMethodDefinition, param: RpcParamDefinition): Term.Param = {
    val name = ScalaIdents.termName(param.name)
    val tpe = EkserCodegen.paramType(method, param)
    if (param.required) param"$name: $tpe"
    else
      EkserCodegen.paramDefault(SchemaUtils.unwrapOpt(param.schema)).filterNot(_ => EkserCodegen.isOption(tpe)) match {
        case Some(default) => param"$name: $tpe = $default"
        case None          =>
          EkserCodegen.emptyCollection(tpe) match {
            case Some(empty)                        => param"$name: $tpe = $empty"
            case None if EkserCodegen.isOption(tpe) => param"$name: $tpe = None"
            case None                               => param"$name: Option[$tpe] = None"
          }
      }
  }
}
