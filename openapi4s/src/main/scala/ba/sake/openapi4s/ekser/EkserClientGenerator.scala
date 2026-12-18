package ba.sake.openapi4s
package ekser

import java.nio.file.Paths
import scala.collection.mutable
import scala.meta._
import scala.meta.dialects.Scala34
import ba.sake.regenesca._

/** Generates [[https://github.com/sake92/ekser Ekser]] JSON-RPC clients, like the sttp generator does for HTTP: one
  * `clients/<Tag>Client(rpc: RpcClient)` per OpenRPC tag, with one blocking method per JSON-RPC method, plus a shared
  * `Servers` object with the spec's server URLs. `rpc` is any Ekser `RpcClient`: a `Peer` on a socket or stdio, or an
  * `SttpRpcClient` over HTTP. An error response throws `RpcException`.
  */
class EkserClientGenerator(
    config: OpenApiWriter.Config,
    openApiDefinition: OpenApiDefinition
) extends OpenApiGenerator {

  override def generate(): Seq[GeneratedFileSource] = {
    val clients = RpcMethodDefinitions.groupByTagClassName(openApiDefinition.rpcMethodDefinitions).toList.map {
      case (tagClassName, methods) => clientSource(tagClassName, methods)
    }
    serversSource().toList ++ EkserCodegen
      .errorsSource(config, "clients", openApiDefinition.rpcErrors)
      .toList ++ clients
  }

  private def serversSource(): Option[GeneratedFileSource] =
    Option.when(openApiDefinition.servers.nonEmpty) {
      val serverVals = openApiDefinition.servers.zipWithIndex.map { case (url, idx) =>
        q"val ${Pat.Var(Term.Name(s"server${idx + 1}"))}: String = ${Lit.String(url)}"
      }
      GeneratedFileSource(
        Paths.get("clients/Servers.scala"),
        source"""
        // generated with OpenApi4s
        package ${EkserCodegen.pkgSelect(s"${config.basePackage}.clients")} {
            object Servers { ..$serverVals }
        }
        """
      )
    }

  private def clientSource(tagClassName: String, methods: List[RpcMethodDefinition]): GeneratedFileSource = {
    val clientName = tagClassName + "Client"
    val takenMethodNames = mutable.Set.empty[String]
    val methodDefs =
      methods.map(m => methodDef(m, EkserCodegen.uniqueName(EkserCodegen.methodName(m.name), takenMethodNames)))
    GeneratedFileSource(
      Paths.get(s"clients/$clientName.scala"),
      source"""
      // generated with OpenApi4s
      package ${EkserCodegen.pkgSelect(s"${config.basePackage}.clients")} {
          ..${EkserCodegen.imports(config, methods)}

          class ${Type.Name(clientName)}(rpc: RpcClient) {
              ..$methodDefs
          }
      }
      """
    )
  }

  private def methodDef(method: RpcMethodDefinition, name: String): Defn.Def = {
    // Scala param names are not on the wire, so they are camelCased and made unique
    val takenParamNames = mutable.Set.empty[String]
    val args = method.params.map { param =>
      val argName = Term.Name(EkserCodegen.uniqueName(ScalaIdents.paramName(param.name).value, takenParamNames))
      val tpe = EkserCodegen.paramType(method, param)
      // a param that may be left out is left out when it's None; collections are always sent
      val (scalaParam, encoded) =
        if (param.required) (param"$argName: $tpe", q"RpcParams.encode($argName)")
        else
          EkserCodegen.emptyCollection(tpe) match {
            case Some(empty) => (param"$argName: $tpe = $empty", q"RpcParams.encode($argName)")
            case None        =>
              val optTpe = if (EkserCodegen.isOption(tpe)) tpe else t"Option[$tpe]"
              (param"$argName: $optTpe = None", q"$argName.flatMap(RpcParams.encode)")
          }
      (param, scalaParam, encoded, param.required || EkserCodegen.emptyCollection(tpe).isDefined)
    }
    // required params first, then the ones with defaults
    val (requiredArgs, optionalArgs) = args.partition(_._4)
    val scalaParams = (requiredArgs ++ optionalArgs).map(_._2)
    val paramsTerm: Term =
      if (args.isEmpty) q"None"
      else
        method.paramStructure match {
          case RpcParamStructure.ByPosition => q"RpcParams.byPosition(..${args.map(_._3)})"
          case _                            =>
            val pairs = args.map { case (param, _, encoded, _) => q"${Lit.String(param.name)} -> $encoded" }
            q"RpcParams.byName(..$pairs)"
        }
    val wireName = Lit.String(method.name)
    val resTpe = EkserCodegen.resultType(method)
    val body: List[Stat] = method.result match {
      case RpcResultDefinition.Notification => List(q"rpc.notify($wireName, $paramsTerm)")
      case RpcResultDefinition.Null         => List(q"rpc.request($wireName, $paramsTerm)", q"()")
      case RpcResultDefinition.Value(_)     => List(q"RpcResult.decode[$resTpe](rpc.request($wireName, $paramsTerm))")
    }
    q"""def ${Term.Name(name)}(..$scalaParams): $resTpe = {
          ..$body
        }"""
  }
}
