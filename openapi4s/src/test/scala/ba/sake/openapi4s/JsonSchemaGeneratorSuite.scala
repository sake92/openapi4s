package ba.sake.openapi4s

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters._

/** Regressions for JSON Schema constructs used by dependency analysis artifacts. */
class JsonSchemaGeneratorSuite extends munit.FunSuite {
  private def schemas(scope: String = "packages"): Path = {
    val folder = Files.createTempDirectory("codeps-json-schema-poc")
    Files.writeString(
      folder.resolve("definitions.json"),
      """{
      "title":"Definitions", "$defs": {
        "ScopeReport": {"type":"object", "required":["scope","cycles"], "properties":{
          "scope":{"type":"string","enum":["packages","files"]},
          "cycles":{"type":"array","items":{"type":"string"}},
          "truncation":{"type":"object","required":["omitted"],"properties":{"omitted":{"type":"integer"}}}
        }},
        "Edge":{"type":"object","required":["source","target","weight"],"properties":{
          "source":{"type":"string"},"target":{"type":"string"},"weight":{"type":["integer","null"],"default":1},
          "priority":{"type":"integer","default":2}
        }}
      }
    }"""
    )
    val report = """{
      "title":"Report","type":"object","required":["packages"],"properties":{
        "packages":{"allOf":[{"$ref":"definitions.json#/$defs/ScopeReport"},
          {"properties":{"scope":{"const":"SCOPE"}}}]},
        "files":{"anyOf":[{"$ref":"definitions.json#/$defs/ScopeReport"},{"type":"null"}]},
        "edge":{"$ref":"definitions.json#/$defs/Edge"}
      }
    }""".replace("SCOPE", scope)
    Files.writeString(folder.resolve("report.json"), report)
    folder
  }

  private def generate(folder: Path): String = {
    val target = Files.createTempDirectory("codeps-json-schema-generated")
    OpenApiWriter(
      OpenApiWriter.Config(
        url = folder.toString,
        baseFolder = target,
        basePackage = "poc.models",
        models = "tupson",
        framework = "none"
      )
    ).write()
    val files = Files.walk(target)
    try files.iterator.asScala.filter(_.toString.endsWith(".scala")).map(Files.readString(_)).mkString("\n")
    finally files.close()
  }

  test("inline object allOf retains required field and narrows scope to const") {
    val generated = generate(schemas())
    assert(
      generated.contains("""packages: (scope: "packages", cycles: Seq[String], truncation: Patch[(omitted: Long)])"""),
      generated
    )
    assert(generated.contains("scope: \"packages\""), generated)
    assert(generated.contains("truncation: Patch["), generated)
    assert(!generated.contains("Option[Option["), generated)
  }

  test("nullable referenced object stays typed instead of generic JSON") {
    val generated = generate(schemas())
    assert(generated.contains("files: Patch[Option[ScopeReport]] = Patch.Keep"), generated)
    assert(!generated.contains("Option[Json]"), generated)
  }

  test("required nullable integer schema default becomes a constructor default") {
    val generated = generate(schemas())
    assert(generated.contains("weight: Option[Long] = Some(1L)"), generated)
  }

  test("required collections and nullables default to empty, after the fields without a default") {
    val folder = Files.createTempDirectory("json-schema-empty-defaults")
    Files.writeString(
      folder.resolve("node.json"),
      """{"title":"Node","type":"object","required":["tags","labels","note","id","ids"],
        |"properties":{"tags":{"type":"array","items":{"type":"string"}},
        |"labels":{"type":"object","additionalProperties":{"type":"string"}},
        |"note":{"type":["string","null"]},"extra":{"type":"string"},"id":{"type":"string"},
        |"ids":{"type":"array","uniqueItems":true,"items":{"type":"string"}}},
        |"additionalProperties":true}""".stripMargin
    )
    val generated = generate(folder)
    assert(
      generated.contains(
        "case class Node(id: String, tags: Seq[String] = Seq.empty, labels: Map[String, String] = Map.empty, " +
          "note: Option[String] = None, extra: Patch[String] = Patch.Keep, ids: Set[String] = Set.empty, " +
          "@other additionalProperties: Map[String, Json] = Map.empty)"
      ),
      generated
    )
  }

  test("a key that may be left out defaults to Patch.Keep, even with a schema default") {
    val generated = generate(schemas())
    assert(generated.contains("priority: Patch[Long] = Patch.Keep"), generated)
  }

  test("anonymous objects stay named tuples, skipping defaults and keeping non-identifier keys") {
    val folder = Files.createTempDirectory("json-schema-anonymous")
    Files.writeString(
      folder.resolve("settings.json"),
      """{
      "title":"Settings","type":"object","required":["retry"],"properties":{
        "retry":{"type":"object","properties":{"max-attempts":{"type":"integer","default":3},"@id":{"type":"string"}}}
      }
    }"""
    )
    val generated = generate(folder)
    assert(generated.contains("retry: (`max-attempts`: Patch[Long], `@id`: Patch[String])"), generated)
    assert(!generated.contains("Settings__"), generated)
  }

  test("decimal integer defaults generate exact constructor literals") {
    val folder = schemas()
    val path = folder.resolve("definitions.json")
    Files.writeString(path, Files.readString(path).replace("\"default\":1", "\"default\":1.0"))
    assert(generate(folder).contains("weight: Option[Long] = Some(1L)"))
  }

  test("invalid integer defaults fail generation instead of dropping the field") {
    val folder = schemas()
    val path = folder.resolve("definitions.json")
    Files.writeString(path, Files.readString(path).replace("\"default\":1", "\"default\":1.5"))
    intercept[exceptions.UnsupportedSchemaException] { generate(folder) }
  }

  test("contradictory const intersection fails instead of dropping or widening a field") {
    intercept[exceptions.UnsupportedSchemaException] {
      generate(schemas("symbols"))
    }
  }

  test("unresolved and recursive allOf definitions retain the existing generation path") {
    val recursive = SchemaDefinition.AllOf(List(SchemaDefinition.Ref("Recursive")))
    val unknown = SchemaDefinition.AllOf(List(SchemaDefinition.Unknown()))
    val definition = OpenApiDefinition(
      NamedSchemaDefinitions(
        Seq(
          SchemaDefinition.Named("Recursive", recursive),
          SchemaDefinition.Named("UnknownIntersection", unknown)
        )
      ),
      PathDefinitions(List.empty)
    )
    val config = OpenApiWriter.Config(
      url = "unused",
      baseFolder = Files.createTempDirectory("json-schema-legacy"),
      basePackage = "poc.models",
      models = "tupson",
      framework = "none"
    )
    new tupson.TupsonModelGenerator(config, definition).generate()
  }
}
