package ba.sake.openapi4s

import java.nio.file.{Files, Path}
import scala.concurrent.duration._

class AdditionalPropertiesSuite extends munit.FunSuite {
  override def munitTimeout = 10.minutes

  test("additionalProperties next to named properties is kept on the object schema") {
    val definition = OpenApiDefinition.parse(TestUtils.getResourceUrl("additional_properties.yaml"))
    def additional(name: String): Boolean =
      definition.namedSchemaDefinitions.defs.find(_.name == name).get.schema match {
        case obj: SchemaDefinition.Obj => obj.additionalProperties
        case other                     => fail(s"$name is not an object: $other")
      }
    assert(additional("Settings"))
    assert(additional("Open"))
    assert(!additional("Closed"))
    assert(!additional("Plain"))
  }

  test("tupson models capture additional properties with @other") {
    val folder = generate()
    def model(name: String) = Files.readString(folder.resolve(s"example/models/$name.scala"))
    val otherField = "@other additionalProperties: Map[String, Json]"
    // Cat is generated into Pet.scala, next to its sealed trait
    Seq("Settings", "Open", "Pet", "Extended").foreach { name =>
      assert(model(name).contains(otherField), model(name))
    }
    Seq("Closed", "Plain").foreach { name =>
      assert(!model(name).contains("@other"), model(name))
    }
    assert(model("Clash").contains("@other _additionalProperties: Map[String, Json]"), model("Clash"))
  }

  test("tupson models round-trip additional properties") {
    val folder = generate()
    Files.writeString(folder.resolve("AdditionalPropertiesCheck.scala"), resource("additional_properties_check.scala"))
    CompilationTestUtils.runGenerated(
      folder,
      "3.9.0",
      Seq("ba.sake::tupson:0.35.1-SNAPSHOT"),
      "AdditionalPropertiesCheck"
    )
  }

  private def generate(): Path = {
    val folder = Files.createTempDirectory("openapi4s-additional-properties")
    OpenApiWriter(
      OpenApiWriter.Config(
        url = TestUtils.getResourceUrl("additional_properties.yaml"),
        baseFolder = folder,
        basePackage = "example",
        models = "tupson",
        framework = "none",
        validation = "none"
      )
    ).write()
    folder
  }

  private def resource(name: String): String = {
    val stream = getClass.getResourceAsStream(s"/$name")
    try new String(stream.readAllBytes(), java.nio.charset.StandardCharsets.UTF_8)
    finally stream.close()
  }
}
