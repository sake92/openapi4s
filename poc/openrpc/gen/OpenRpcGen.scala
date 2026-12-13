//> using dep io.swagger.parser.v3:swagger-parser:2.1.48

/** POC generator: OpenRPC document -> Scala 3 sources, split like openapi4s does for OpenAPI:
  *
  *   - models: `<pkg>/models/<Api>Models.scala` (tupson case classes, nothing JSON-RPC specific)
  *   - client: `<pkg>/client/<Api>Client.scala`
  *   - server: `<pkg>/server/<Api>Server.scala` (stub: one case per method with a TODO body)
  *   - client and server also get the protocol, `<pkg>/<Api>Method.scala` (method enum + spec errors), and the support
  *     file `<supportPkg>/JsonRpc.scala`
  *
  * Parsing: Jackson reads the OpenRPC envelope (methods, content descriptors, errors). Every schema (components and
  * inline ones from params/results) is put into a synthetic OpenAPI 3.1 document and resolved by swagger-parser;
  * OpenRPC's `#/components/schemas/X` refs are the same path as OpenAPI's.
  *
  * Usage: scala-cli run gen -- <spec.json> <outDir> <pkg> <supportPkg> [models,client,server]
  */

import com.fasterxml.jackson.databind.{JsonNode, ObjectMapper}
import io.swagger.v3.oas.models.media.Schema
import io.swagger.v3.parser.OpenAPIV3Parser
import io.swagger.v3.parser.core.models.ParseOptions

import java.nio.file.{Files, Path}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

final case class Param(name: String, required: Boolean, tpe: String)
final case class ErrorDef(code: Int, message: String)
final case class Method(
    name: String,
    summary: Option[String],
    params: Seq[Param],
    resultType: Option[String], // None => notification (OpenRPC: no `result`)
    structure: String, // by-name | by-position | either
    errors: Seq[ErrorDef]
)
final case class Spec(title: String, apiName: String, methods: Seq[Method], models: Seq[String])

@main def gen(
    specPath: String,
    outDir: String,
    pkg: String,
    supportPkg: String,
    partsArg: String = "models,client,server"
): Unit = {
  val parts = partsArg.split(",").map(_.trim).toSet
  val spec = parseSpec(Path.of(specPath))
  val api = spec.apiName
  val specFile = Path.of(specPath).getFileName.toString
  val pkgDir = pkg.replace('.', '/')

  def write(rel: String, src: String): Unit = {
    val out = Path.of(outDir, rel)
    Files.createDirectories(out.getParent)
    Files.writeString(out, s"// GENERATED from $specFile by the OpenRPC POC generator.\n$src")
    println(s"generated $out")
  }

  if parts("models") then write(s"$pkgDir/models/${api}Models.scala", Render.models(pkg, spec))
  if parts("client") || parts("server") then {
    write(s"${supportPkg.replace('.', '/')}/JsonRpc.scala", Render.support(supportPkg))
    write(s"$pkgDir/${api}Method.scala", Render.protocol(pkg, supportPkg, spec))
  }
  if parts("client") then write(s"$pkgDir/client/${api}Client.scala", Render.client(pkg, supportPkg, spec))
  if parts("server") then write(s"$pkgDir/server/${api}Server.scala", Render.server(pkg, supportPkg, spec))
}

/* ================================================================ parsing */

def parseSpec(path: Path): Spec = {
  val mapper = ObjectMapper()
  val doc = mapper.readTree(path.toFile)
  def fields(n: JsonNode, field: String): Iterator[(String, JsonNode)] =
    Option(n.get(field)).iterator.flatMap(_.properties().asScala.map(e => e.getKey -> e.getValue))
  def text(n: JsonNode, field: String): Option[String] = Option(n.get(field)).map(_.asText())

  val title = text(doc.get("info"), "title").getOrElse("Api")
  val components = Option(doc.get("components")).getOrElse(mapper.createObjectNode())

  // content descriptors may be `#/components/contentDescriptors/X` refs
  val cdComponents = fields(components, "contentDescriptors").toMap
  def resolveCd(n: JsonNode): JsonNode = text(n, "$ref") match {
    case Some(ref) =>
      cdComponents.getOrElse(ref.stripPrefix("#/components/contentDescriptors/"), sys.error(s"unresolved $ref"))
    case None => n
  }

  // 1. read the envelope; inline schemas are collected under synthetic keys
  final case class RawParam(name: String, required: Boolean, schemaKey: String)
  final case class RawMethod(
      name: String,
      summary: Option[String],
      params: Seq[RawParam],
      resultKey: Option[String],
      structure: String,
      errors: Seq[ErrorDef]
  )
  val inlineSchemas = mutable.LinkedHashMap.empty[String, JsonNode]
  val rawMethods = doc.get("methods").elements().asScala.toSeq.map { m =>
    val name = m.get("name").asText()
    val params = Option(m.get("params")).toSeq.flatMap(_.elements().asScala).map(resolveCd).map { cd =>
      val pName = cd.get("name").asText()
      val key = s"${pascal(name)}${pascal(pName)}"
      inlineSchemas(key) = cd.get("schema")
      RawParam(pName, Option(cd.get("required")).exists(_.asBoolean()), key) // OpenRPC default: required = false
    }
    val resultKey = Option(m.get("result")).map(resolveCd).map { cd =>
      val key = s"${pascal(name)}Result"
      inlineSchemas(key) = cd.get("schema")
      key
    }
    val errors = Option(m.get("errors")).toSeq.flatMap(_.elements().asScala).map { e =>
      ErrorDef(e.get("code").asInt(), e.get("message").asText())
    }
    RawMethod(name, text(m, "summary"), params, resultKey, text(m, "paramStructure").getOrElse("either"), errors)
  }

  // 2. synthetic OpenAPI 3.1 doc -> swagger-parser
  val synthetic = mapper.createObjectNode()
  synthetic.put("openapi", "3.1.0")
  synthetic.putObject("info").put("title", title).put("version", "0")
  val schemasNode = synthetic.putObject("components").putObject("schemas")
  fields(components, "schemas").foreach((k, v) => schemasNode.set[JsonNode](k, v))
  inlineSchemas.foreach((k, v) =>
    schemasNode.set[JsonNode](s"__inline__$k", v)
  ) // prefixed: never clash with named ones
  val opts = ParseOptions()
  opts.setResolve(true)
  val parsed = OpenAPIV3Parser().readContents(mapper.writeValueAsString(synthetic), null, opts)
  Option(parsed.getMessages).map(_.asScala).getOrElse(Nil).foreach(msg => System.err.println(s"[swagger-parser] $msg"))
  val types = TypeMapper(parsed.getOpenAPI.getComponents.getSchemas.asScala.toMap)

  // 3. schemas -> Scala types
  val methods = rawMethods.map { m =>
    Method(
      m.name,
      m.summary,
      m.params.map(p => Param(p.name, p.required, types.inlineType(p.schemaKey))),
      m.resultKey.map(types.inlineType),
      m.structure,
      m.errors
    )
  }
  Spec(title, pascal(title), methods, types.caseClasses)
}

/** JSON Schema (as parsed by swagger-parser) -> Scala types; objects become tupson case classes. */
final class TypeMapper(schemas: Map[String, Schema[?]]) {
  private val ccDefs = mutable.LinkedHashMap.empty[String, String]
  def caseClasses: Seq[String] = ccDefs.values.toSeq

  def inlineType(key: String): String = scalaType(schemas(s"__inline__$key"), key)

  private def typesOf(s: Schema[?]): Set[String] =
    Option(s.getTypes).map(_.asScala.toSet).getOrElse(Set.empty) ++ Option(s.getType)
  private def deref(s: Schema[?]): Schema[?] =
    Option(s.get$ref).map(r => schemas(r.stripPrefix("#/components/schemas/"))).getOrElse(s)
  private def isObject(s: Schema[?]): Boolean =
    Option(s.getProperties).exists(!_.isEmpty) || Option(s.getAllOf).exists(!_.isEmpty)

  /** Properties and required names, flattening allOf (+ refs). */
  private def props(s: Schema[?]): (Seq[(String, Schema[?])], Set[String]) = {
    val own = Option(s.getProperties).map(_.asScala.toSeq).getOrElse(Nil)
    val req = Option(s.getRequired).map(_.asScala.toSet).getOrElse(Set.empty)
    Option(s.getAllOf).map(_.asScala.toSeq).getOrElse(Nil).map(deref).map(props).foldLeft((own, req)) {
      case ((p1, r1), (p2, r2)) => (p2 ++ p1, r1 ++ r2)
    }
  }

  private def scalaType(s: Schema[?], hint: String): String = Option(s.get$ref) match {
    case Some(ref) =>
      val name = ref.stripPrefix("#/components/schemas/")
      val target = schemas(name)
      if isObject(target) then { caseClass(name, target); name }
      else scalaType(target, name)
    case None =>
      val ts = typesOf(s)
      if ts == Set("null") then "Unit"
      else {
        val base = (ts - "null").headOption match {
          case Some("integer")  => if s.getFormat == "int64" then "Long" else "Int"
          case Some("number")   => "Double"
          case Some("string")   => "String"
          case Some("boolean")  => "Boolean"
          case Some("array")    => s"Seq[${scalaType(s.getItems, hint + "Item")}]"
          case _ if isObject(s) => caseClass(hint, s); hint
          case _                => "Json" // {} / free-form / oneOf...: out of POC scope
        }
        if ts.contains("null") then s"Option[$base]" else base
      }
  }

  private def caseClass(name: String, s: Schema[?]): Unit =
    if !ccDefs.contains(name) then {
      ccDefs(name) = "" // reserve first, for recursive types
      val (ps, req) = props(s)
      val fields = ps.map { (pName, pSchema) =>
        val t = scalaType(pSchema, name + pascal(pName))
        if req(pName) then s"${ident(pName)}: $t" else s"${ident(pName)}: Option[$t] = None"
      }
      ccDefs(name) = s"final case class $name(\n    ${fields.mkString(",\n    ")}\n) derives JsonRW"
    }
}

/* ================================================================ rendering */

object Render {

  def models(pkg: String, spec: Spec): String =
    s"""package $pkg.models
       |
       |import ba.sake.tupson.{*, given}
       |
       |${spec.models.mkString("\n\n")}
       |""".stripMargin

  /** Method enum (wire names) + errors declared in the spec. Shared by client and server. */
  def protocol(pkg: String, supportPkg: String, spec: Spec): String = {
    val api = spec.apiName
    val cases = spec.methods.map(m => s"""  case ${pascal(m.name)} extends ${api}Method("${m.name}")""")
    val errors = spec.methods.flatMap(_.errors).distinct.map { e =>
      s"""  val ${pascal(e.message)} = RpcError(${e.code}, "${e.message}")"""
    }
    s"""package $pkg
       |
       |import $supportPkg.RpcError
       |
       |/** The methods of ${spec.title}. `wireName` is the JSON-RPC `method`. */
       |enum ${api}Method(val wireName: String) {
       |${cases.mkString("\n")}
       |}
       |
       |object ${api}Method {
       |  def fromWireName(name: String): Option[${api}Method] = values.find(_.wireName == name)
       |}
       |
       |/** Errors declared in the spec. */
       |object ${api}Errors {
       |${errors.mkString("\n")}
       |}
       |""".stripMargin
  }

  def client(pkg: String, supportPkg: String, spec: Spec): String = {
    val api = spec.apiName
    val hasNotifications = spec.methods.exists(_.resultType.isEmpty)
    val methods = spec.methods.map { m =>
      val args = m.params.map { p =>
        if p.required then s"${ident(p.name)}: ${p.tpe}" else s"${ident(p.name)}: Option[${p.tpe}] = None"
      }
      val wireName = s"${api}Method.${pascal(m.name)}.wireName"
      val call = m.resultType match {
        case Some(t) => s"RpcResult.decode[$t](send($wireName, params))"
        case None    => s"notify($wireName, params)"
      }
      val doc = m.summary.map(s => s"  /** $s */\n").getOrElse("")
      s"""$doc  def ${ident(camel(m.name))}(${args.mkString(", ")}): ${m.resultType.getOrElse("Unit")} = {
         |    val params = ${encodeParams(m)}
         |    $call
         |  }""".stripMargin
    }
    val notifyParam = if hasNotifications then ",\n    notify: (String, Option[Json]) => Unit" else ""
    s"""package $pkg.client
       |
       |import ba.sake.tupson.{*, given}
       |import $supportPkg.{*, given}
       |import $pkg.${api}Method
       |import $pkg.models.*
       |
       |/** Blocking ${spec.title} client.
       |  *
       |  * @param send
       |  *   sends one JSON-RPC request (method, params) and returns its `result`; throws [[RpcException]] for an error
       |  *   response
       |  */
       |class ${api}Client(
       |    send: (String, Option[Json]) => Json$notifyParam
       |) {
       |
       |${methods.mkString("\n\n")}
       |}
       |""".stripMargin
  }

  def server(pkg: String, supportPkg: String, spec: Spec): String = {
    val api = spec.apiName
    val cases = spec.methods.map { m =>
      val structure = m.structure match {
        case "by-name"     => "ParamStructure.ByName"
        case "by-position" => "ParamStructure.ByPosition"
        case _             => "ParamStructure.Either"
      }
      val readerStmt =
        if m.params.isEmpty then s"        RpcParams.reader(params, $structure)"
        else s"        val p = RpcParams.reader(params, $structure${m.params.map(p => s", \"${p.name}\"").mkString})"
      val reads = m.params.map { p =>
        val fn = if p.required then s"required[${p.tpe}]" else s"optional[${p.tpe}]"
        s"""        val ${ident(p.name)} = p.$fn("${p.name}")"""
      }
      val todo = m.resultType match {
        case Some(t) => s"""        throw RpcException(RpcError.notImplemented("TODO: return $t"))"""
        case None    => s"""        throw RpcException(RpcError.notImplemented("TODO: handle notification"))"""
      }
      (s"      case ${api}Method.${pascal(m.name)} =>" +: readerStmt +: reads :+ todo).mkString("\n")
    }
    s"""package $pkg.server
       |
       |import ba.sake.tupson.{*, given}
       |import $supportPkg.{*, given}
       |import $pkg.{${api}Errors, ${api}Method}
       |import $pkg.models.*
       |
       |class ${api}Server {
       |
       |  /** Handles one request or notification. Returns the JSON-RPC `result`, built with `RpcResult(value)`. Throw
       |    * [[RpcException]] for an error response.
       |    */
       |  def handle(method: String, params: Option[Json]): Json = {
       |    val m = ${api}Method.fromWireName(method).getOrElse(throw RpcException(RpcError.methodNotFound(method)))
       |    m match {
       |${cases.mkString("\n")}
       |    }
       |  }
       |}
       |""".stripMargin
  }

  private def encodeParams(m: Method): String = {
    def enc(p: Param) =
      if p.required then s"RpcParams.encode(${ident(p.name)})" else s"${ident(p.name)}.flatMap(RpcParams.encode)"
    m.structure match {
      case "by-name" => s"RpcParams.byName(${m.params.map(p => s"\"${p.name}\" -> ${enc(p)}").mkString(", ")})"
      case _         => s"RpcParams.byPosition(${m.params.map(enc).mkString(", ")})"
    }
  }

  /** Spec-independent support code. Generated into the user's code base, so there is no runtime library. */
  def support(supportPkg: String): String =
    s"""package $supportPkg
       |
       |import scala.collection.immutable.VectorMap
       |import scala.util.control.NonFatal
       |import ba.sake.tupson.{*, given}
       |
       |/** A JSON-RPC error object. */
       |final case class RpcError(code: Int, message: String, data: Option[Json] = None) {
       |  def toJson: Json =
       |    Json.Obj(VectorMap("code" -> Json.Num(code.toString), "message" -> Json.Str(message)) ++ data.map("data" -> _))
       |}
       |
       |object RpcError {
       |  def parseError(msg: String): RpcError = RpcError(-32700, s"Parse error: $$msg")
       |  def invalidRequest(msg: String): RpcError = RpcError(-32600, s"Invalid Request: $$msg")
       |  def methodNotFound(method: String): RpcError = RpcError(-32601, s"Method not found: $$method")
       |  def invalidParams(msg: String): RpcError = RpcError(-32602, s"Invalid params: $$msg")
       |  def internalError(msg: String): RpcError = RpcError(-32603, s"Internal error: $$msg")
       |  def notImplemented(msg: String): RpcError = RpcError(-32000, s"Not implemented: $$msg")
       |
       |  def fromJson(json: Json): RpcError = json match {
       |    case Json.Obj(f) =>
       |      val code = f.get("code").collect { case Json.Num(raw) => raw.toDouble.toInt }.getOrElse(-32603)
       |      val message = f.get("message").collect { case Json.Str(s) => s }.getOrElse("")
       |      RpcError(code, message, f.get("data"))
       |    case other => internalError(s"malformed error object: $${other.toJson()}")
       |  }
       |}
       |
       |/** A JSON-RPC error: thrown by server code to respond with it, and by the client when it receives one. */
       |final class RpcException(val error: RpcError) extends RuntimeException(s"[$${error.code}] $${error.message}")
       |
       |/** Encodes results (server) and decodes them (client). */
       |object RpcResult {
       |  // tupson has no direct value <-> AST conversion, so go through a string
       |  def apply[A: JsonRW](value: A): Json = value.toJson().parseJson[Json]
       |
       |  def decode[A: JsonRW](json: Json): A =
       |    try json.toJson().parseJson[A]
       |    catch {
       |      case NonFatal(e) => throw RpcException(RpcError.internalError(s"cannot decode result: $${e.getMessage}"))
       |    }
       |}
       |
       |/** For methods whose result is `null`. */
       |given JsonRW[Unit] = JsonRW[Json].bimap(_ => ())(_ => Json.Null)
       |
       |enum ParamStructure {
       |  case ByName, ByPosition, Either
       |}
       |
       |object RpcParams {
       |
       |  def encode[A: JsonRW](value: A): Option[Json] = Some(RpcResult(value))
       |
       |  /** `None` = param absent. Trailing absent params are dropped, absent ones in the middle become `null`. */
       |  def byPosition(values: Option[Json]*): Option[Json] = {
       |    val trimmed = values.reverse.dropWhile(_.isEmpty).reverse
       |    Option.when(trimmed.nonEmpty)(Json.Arr(trimmed.map(_.getOrElse(Json.Null)).toVector))
       |  }
       |
       |  def byName(values: (String, Option[Json])*): Option[Json] =
       |    Some(Json.Obj(VectorMap.from(values.collect { case (k, Some(v)) => k -> v })))
       |
       |  /** Reads incoming params. Throws [[RpcException]] (invalid params) if they don't fit the method. */
       |  def reader(params: Option[Json], structure: ParamStructure, names: String*): Reader = params match {
       |    case None | Some(Json.Null) => Reader(_ => None, names)
       |    case Some(Json.Arr(values)) if structure != ParamStructure.ByName =>
       |      if values.size > names.size then invalid(s"expected at most $${names.size} params, got $${values.size}")
       |      Reader(name => values.lift(names.indexOf(name)), names) // by position: the name's index in the spec
       |    case Some(Json.Obj(fields)) if structure != ParamStructure.ByPosition =>
       |      val unknown = fields.keySet -- names
       |      if unknown.nonEmpty then invalid(s"unknown params: $${unknown.mkString(", ")}")
       |      Reader(fields.get, names)
       |    case Some(other) =>
       |      invalid(s"params must be passed $${structure.toString.toLowerCase}, got: $${other.toJson()}")
       |  }
       |
       |  /** Reads params by name, whether they were sent by name or by position. */
       |  final class Reader private[RpcParams] (values: String => Option[Json], names: Seq[String]) {
       |    def required[A: JsonRW](name: String): A =
       |      optional[A](name).getOrElse(invalid(s"missing required param '$$name'"))
       |
       |    def optional[A: JsonRW](name: String): Option[A] = {
       |      require(names.contains(name), s"'$$name' is not a param of this method, expected one of: $${names.mkString(", ")}")
       |      values(name).filterNot(_ == Json.Null).map { json =>
       |        try json.toJson().parseJson[A]
       |        catch { case NonFatal(e) => invalid(s"'$$name': $${e.getMessage}") }
       |      }
       |    }
       |  }
       |
       |  private def invalid(msg: String): Nothing = throw RpcException(RpcError.invalidParams(msg))
       |}
       |""".stripMargin
}

/* ================================================================ naming */

def pascal(s: String): String =
  s.split("[^A-Za-z0-9]+").filter(_.nonEmpty).map(w => w.head.toUpper + w.tail).mkString

def camel(s: String): String = { val p = pascal(s); p.head.toLower + p.tail }

val keywords = Set("type", "class", "object", "def", "val", "var", "match", "case", "enum", "given", "then", "end")
def ident(s: String): String =
  if keywords(s) || !s.matches("[A-Za-z_][A-Za-z0-9_]*") then s"`$s`" else s
