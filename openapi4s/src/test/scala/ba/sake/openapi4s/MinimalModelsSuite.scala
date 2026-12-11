package ba.sake.openapi4s

import java.nio.file.{Files, Path}
import scala.concurrent.duration.Duration

class MinimalModelsSuite extends munit.FunSuite {

  // first CI run resolves deps, so the default 30s timeout is not enough
  override def munitTimeout: Duration = Duration(10, "min")

  private val url = TestUtils.getResourceUrl("minimal_models.yaml")
  private val definition = OpenApiDefinition.parse(url)

  private val errorModels = List("ApiError", "NotFoundError", "Problem", "ProblemDetail")
  private val orderModels = List("Base", "CreateOrder", "MetaValue", "Order", "OrderItem", "OrderStatus", "Region")
  private val petModels = List("Cat", "Dog", "Pet", "PetPage")
  private val allModelNames = (errorModels ++ orderModels ++ petModels :+ "Unused").sorted

  private def config(
      framework: String = "none",
      client: String = "none",
      tags: Option[List[String]] = None,
      excludeTags: Option[List[String]] = None,
      serverTags: Option[List[String]] = None,
      clientTags: Option[List[String]] = None,
      allModels: Boolean = false
  ) = OpenApiWriter.Config(
    url = url,
    baseFolder = Path.of("unused"),
    basePackage = "com.example.minimal",
    models = "tupson",
    framework = framework,
    client = client,
    tags = tags,
    excludeTags = excludeTags,
    serverTags = serverTags,
    clientTags = clientTags,
    allModels = allModels
  )

  private def modelNames(c: OpenApiWriter.Config): List[String] =
    OpenApiWriter.modelDefinition(c, definition).namedSchemaDefinitions.defs.map(_.name).toList.sorted

  test("error schemas include component responses, 4XX/5XX and default responses of all operations") {
    val errorRefs = definition.errorSchemas.flatMap(ModelReachability.refNames).distinct.sorted
    assertEquals(errorRefs, List("ApiError", "NotFoundError", "Problem"))
  }

  test("no tag filters keeps all models") {
    assertEquals(modelNames(config(framework = "http4s")), allModelNames)
    assertEquals(modelNames(config()), allModelNames)
  }

  test("tags keep reachable models plus error models") {
    assertEquals(
      modelNames(config(framework = "http4s", tags = Some(List("orders")))),
      (orderModels ++ errorModels).sorted
    )
    assertEquals(modelNames(config(client = "sttp", tags = Some(List("pets")))), (petModels ++ errorModels).sorted)
  }

  test("models-only generation honours tags") {
    assertEquals(modelNames(config(excludeTags = Some(List("pets")))), (orderModels ++ errorModels).sorted)
  }

  test("server and client selections are unioned") {
    val c = config(
      framework = "http4s",
      client = "sttp",
      serverTags = Some(List("orders")),
      clientTags = Some(List("pets"))
    )
    assertEquals(modelNames(c), allModelNames.filterNot(_ == "Unused"))
  }

  test("inactive side's tag filters are ignored") {
    // client tags set, but no client generated: server has no filter, so all models are kept
    assertEquals(modelNames(config(framework = "http4s", clientTags = Some(List("pets")))), allModelNames)
  }

  test("unknown tag keeps only error models") {
    assertEquals(modelNames(config(framework = "http4s", tags = Some(List("nope")))), errorModels.sorted)
  }

  test("allModels escape hatch generates everything") {
    assertEquals(
      modelNames(config(framework = "http4s", tags = Some(List("orders")), allModels = true)),
      allModelNames
    )
  }

  test("minimal generated sources compile") {
    val baseFolder = Files.createTempDirectory("openapi4s-compile-minimal")
    val written = OpenApiWriter(
      config(client = "sttp", tags = Some(List("pets"))).copy(baseFolder = baseFolder)
    ).write()
    val files = written.map(_.file.getFileName.toString).toSet
    assert(files.contains("PetPage.scala"), files)
    assert(files.contains("Dog.scala"), files) // only reachable via discriminator mapping
    assert(files.contains("ApiError.scala"), files)
    assert(!files.contains("Unused.scala"), files)
    assert(!files.contains("Order.scala"), files)
    CompilationTestUtils.compileGenerated(
      baseFolder.resolve("com/example/minimal"),
      scalaVersion = "3.9.0",
      dependencies = Seq(
        "com.softwaremill.sttp.client4::core:4.1.0",
        "ba.sake::tupson:0.35.1-SNAPSHOT",
        "ba.sake::tupson-sttp:0.35.1-SNAPSHOT",
        "ba.sake::validson:0.20.0"
      )
    )
  }
}
