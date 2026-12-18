package ba.sake.openapi4s

import java.nio.file.{Files, Path}
import scala.concurrent.duration._

class EnumFallbackSuite extends munit.FunSuite {
  override def munitTimeout = 10.minutes

  test("enumFallback adds a @fallback case to named string enums and discriminated oneOfs") {
    val folder = generate()
    def model(name: String) = Files.readString(folder.resolve(s"example/models/$name.scala"))
    assert(model("Color").contains("@fallback case Unknown"), model("Color"))
    // Unknown is a spec value, so the fallback case takes the next free name
    assert(model("Status").contains("@fallback case Unknown2"), model("Status"))
    assert(
      model("Shape").contains(
        "@fallback case class UnknownShape2(`type`: String, @other rest: Map[String, Json]) extends Shape"
      ),
      model("Shape")
    )
    assert(
      model("Event").contains("@fallback case class UnknownEvent(rest: String, @other rest2: Map[String, Json])"),
      model("Event")
    )
  }

  test("without enumFallback no fallback cases are generated") {
    val folder = generate(enumFallback = false)
    Seq("Color", "Status", "Shape", "Event").foreach { name =>
      val generated = Files.readString(folder.resolve(s"example/models/$name.scala"))
      assert(!generated.contains("@fallback"), generated)
    }
  }

  test("regeneration keeps the fallback cases") {
    val folder = generate()
    val models = Seq("Color", "Status", "Shape", "Event").map(n => folder.resolve(s"example/models/$n.scala"))
    val first = models.map(Files.readString)
    generate(folder = folder)
    assertEquals(models.map(Files.readString), first)
  }

  test("enumFallback needs tupson models") {
    val error = intercept[RuntimeException](generate(models = "circe"))
    assertEquals(error.getMessage, "Incompatible config: --enumFallback needs --models tupson, not 'circe'.")
  }

  test("unknown values parse as the fallback case and round-trip") {
    val folder = generate()
    Files.writeString(folder.resolve("EnumFallbackCheck.scala"), resource("enum_fallback_check.scala"))
    CompilationTestUtils.runGenerated(folder, "3.9.0", Seq("ba.sake::tupson:0.37.0"), "EnumFallbackCheck")
  }

  test("fallback enums compile with Sharaf query and path param derivation") {
    val folder = generate(framework = "sharaf")
    CompilationTestUtils.compileGenerated(
      folder,
      "3.9.0",
      Seq("ba.sake::sharaf-potateh:0.25.0", "ba.sake::tupson:0.37.0")
    )
  }

  private def generate(
      enumFallback: Boolean = true,
      models: String = "tupson",
      framework: String = "none",
      folder: Path = Files.createTempDirectory("openapi4s-enum-fallback")
  ): Path = {
    OpenApiWriter(
      OpenApiWriter.Config(
        url = TestUtils.getResourceUrl("enum_fallback.yaml"),
        baseFolder = folder,
        basePackage = "example",
        models = models,
        framework = framework,
        enumFallback = enumFallback
      )
    ).write()
    folder
  }

  private def resource(name: String): String =
    new String(getClass.getResourceAsStream(s"/$name").readAllBytes(), "UTF-8")
}
