package ba.sake.openapi4s

import java.nio.file.{Files, Path, StandardCopyOption}
import scala.concurrent.duration.Duration

/** Inline (unnamed) bodies as tupson named tuples, primitive unions in params, tags differing in case and keyword path
  * params.
  */
class InlineBodiesCompilationSuite extends munit.FunSuite {

  // first CI run resolves deps, so the default 30s timeout is not enough
  override def munitTimeout: Duration = Duration(10, "min")

  private val url = TestUtils.getResourceUrl("inline_bodies.yaml")

  test("primitive unions in path and query params become String") {
    val op = OpenApiDefinition.parse(url).pathDefinitions.defs.find(_.operationId == "getContact").get
    val str = SchemaDefinition.Str(None, None, None, None)
    assertEquals(op.pathSegments.collect { case PathSegment.Param(_, schema) => schema }, List(str))
    assertEquals(op.queryParams.map(_.schema), List(str))
  }

  test("inline bodies are skipped unless enabled") {
    def bodies(inline: Boolean) = OpenApiDefinition
      .parse(url, inlineBodies = inline)
      .pathDefinitions
      .defs
      .find(_.operationId == "createContact")
      .map(op => (op.reqBody.isDefined, op.resBody.isDefined))
    assertEquals(bodies(inline = false), Some((false, false)))
    assertEquals(bodies(inline = true), Some((true, true)))
  }

  test("inline allOf of a $ref and an object is flattened") {
    val op = OpenApiDefinition
      .parse(url, inlineBodies = true)
      .pathDefinitions
      .defs
      .find(_.operationId == "getContact")
      .get
    val props = op.resBody.map(_.schema) match {
      case Some(SchemaDefinition.Obj(props, _)) => props.map(_.name)
      case other                                => fail(s"Expected a flattened object, got ${other}")
    }
    assertEquals(props, List("id", "email", "listIds"))
  }

  test("sttp client with inline bodies compiles and round-trips JSON") {
    val baseFolder = generate(framework = "none", client = "sttp")
    // tags 'contacts' and 'Contacts' share one client
    assertEquals(
      CompilationTestUtils.listScalaFiles(baseFolder.resolve("inlinebodies/clients")),
      List("ContactsClient.scala", "OrdersClient.scala", "ProductsClient.scala", "Servers.scala")
    )
    val check = getClass.getResourceAsStream("/inline_bodies_check.scala")
    try Files.copy(check, baseFolder.resolve("InlineBodiesCheck.scala"), StandardCopyOption.REPLACE_EXISTING)
    finally check.close()
    CompilationTestUtils.runGenerated(
      baseFolder,
      scalaVersion = "3.9.0",
      dependencies = Seq(
        "com.softwaremill.sttp.client4::core:4.1.0",
        "ba.sake::tupson:0.35.1-SNAPSHOT",
        "ba.sake::tupson-sttp:0.35.1-SNAPSHOT",
        "ba.sake::validson:0.20.0"
      ),
      mainClass = "InlineBodiesCheck"
    )
  }

  test("sharaf controllers with inline bodies and keyword path params compile") {
    val baseFolder = generate(framework = "sharaf", client = "none")
    CompilationTestUtils.compileGenerated(
      baseFolder.resolve("inlinebodies"),
      scalaVersion = "3.9.0",
      dependencies = Seq(
        "ba.sake::sharaf-potateh:0.25.0",
        "ba.sake::tupson:0.35.1-SNAPSHOT",
        "ba.sake::validson:0.20.0"
      )
    )
  }

  private def generate(framework: String, client: String): Path = {
    val baseFolder = Files.createTempDirectory(s"openapi4s-inline-bodies-$framework-$client")
    OpenApiWriter(
      OpenApiWriter.Config(
        url = url,
        baseFolder = baseFolder,
        basePackage = "inlinebodies",
        models = "tupson",
        framework = framework,
        client = client
      )
    ).write()
    baseFolder
  }
}
