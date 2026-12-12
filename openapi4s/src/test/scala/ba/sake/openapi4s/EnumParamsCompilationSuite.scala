package ba.sake.openapi4s

import java.nio.file.{Files, Path, StandardCopyOption}
import scala.concurrent.duration.Duration

/** Enum params (inline and `$ref` to a named enum) in path, query and header positions. */
class EnumParamsCompilationSuite extends munit.FunSuite {

  // first CI run resolves deps, so the default 30s timeout is not enough
  override def munitTimeout: Duration = Duration(10, "min")

  test("path param can be a $ref to a named enum") {
    val definition = OpenApiDefinition.parse(TestUtils.getResourceUrl("enum_params.yaml"))
    val op = definition.pathDefinitions.defs.find(_.operationId == "listOrders").get
    assertEquals(
      op.pathSegments.collect { case PathSegment.Param(name, schema) => name -> schema }.head,
      "status" -> SchemaDefinition.Ref("OrderStatus")
    )
  }

  test("sttp client sends enum wire values in path, query and headers") {
    val baseFolder = generate(models = "tupson", framework = "none", client = "sttp")
    val check = getClass.getResourceAsStream("/enum_params_sttp_check.scala")
    try Files.copy(check, baseFolder.resolve("EnumParamsCheck.scala"), StandardCopyOption.REPLACE_EXISTING)
    finally check.close()
    CompilationTestUtils.runGenerated(
      baseFolder,
      scalaVersion = "3.9.0",
      dependencies = Seq(
        "com.softwaremill.sttp.client4::core:4.1.0",
        "ba.sake::tupson:0.36.0",
        "ba.sake::tupson-sttp:0.36.0",
        "ba.sake::validson:0.20.0"
      ),
      mainClass = "EnumParamsCheck"
    )
  }

  test("http4s routes with enum params compile") {
    val baseFolder = generate(models = "circe", framework = "http4s", client = "none")
    CompilationTestUtils.compileGenerated(
      baseFolder.resolve("enumparams"),
      scalaVersion = "3.9.0",
      dependencies = Seq(
        "org.http4s::http4s-dsl:0.23.38",
        "org.http4s::http4s-circe:0.23.38",
        "io.circe::circe-generic:0.14.17"
      )
    )
  }

  test("sharaf controllers with enum params compile") {
    val baseFolder = generate(models = "tupson", framework = "sharaf", client = "none")
    val controller = Files.readString(baseFolder.resolve("enumparams/controllers/OrdersController.scala"))
    // querson fills a missing key from the constructor default, or an empty Seq
    assert(controller.contains("tag: Seq[String], limit: Int = 20"), controller)
    // without `--validation validson` nothing is validated, so validson is not needed
    assert(controller.contains("Request.current.queryParams[QP]"), controller)
    assert(!controller.contains("Validator"), controller)
    CompilationTestUtils.compileGenerated(
      baseFolder.resolve("enumparams"),
      scalaVersion = "3.9.0",
      dependencies = Seq("ba.sake::sharaf-potateh:0.25.0", "ba.sake::tupson:0.36.0", "ba.sake::validson:0.20.0")
    )
  }

  private def generate(models: String, framework: String, client: String): Path = {
    val baseFolder = Files.createTempDirectory(s"openapi4s-enum-params-$models-$framework-$client")
    OpenApiWriter(
      OpenApiWriter.Config(
        url = TestUtils.getResourceUrl("enum_params.yaml"),
        baseFolder = baseFolder,
        basePackage = "enumparams",
        models = models,
        framework = framework,
        client = client
      )
    ).write()
    baseFolder
  }
}
