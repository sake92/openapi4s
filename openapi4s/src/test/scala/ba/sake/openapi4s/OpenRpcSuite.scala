package ba.sake.openapi4s

import java.nio.file.{Files, Path, Paths, StandardCopyOption}
import scala.concurrent.duration.Duration

/** OpenRPC input: parsing, and Ekser servers and clients. */
class OpenRpcSuite extends munit.FunSuite {

  // first CI run resolves deps, so the default 30s timeout is not enough
  override def munitTimeout: Duration = Duration(10, "min")

  private val featuresUrl = TestUtils.getResourceUrl("openrpc_features.json")
  private val ekserDeps = Seq("ba.sake::ekser-core:0.1.0-SNAPSHOT", "ba.sake::tupson:0.37.0")
  private val snapshots = Seq("https://central.sonatype.com/repository/maven-snapshots/")

  test("parses methods, params, results, tags and errors") {
    val definition = OpenApiDefinition.parseInput(featuresUrl).definition
    val methods = definition.rpcMethodDefinitions.map(m => m.name -> m).toMap
    assertEquals(
      definition.rpcMethodDefinitions.map(_.name),
      List("pets/list", "pets/get", "pets.create", "pets_adopted", "store/reset", "ping")
    )
    assertEquals(
      methods("pets/list").params.map(p => (p.name, p.required)),
      List(("limit", false), ("tags", false), ("sort", false))
    )
    // a content descriptor $ref
    assertEquals(methods("pets/get").params.map(p => (p.name, p.required)), List(("petId", true)))
    assertEquals(methods("pets/get").paramStructure, RpcParamStructure.ByPosition)
    assertEquals(methods("pets/get").result, RpcResultDefinition.Value(SchemaDefinition.Ref("Pet")))
    assertEquals(methods("pets_adopted").result, RpcResultDefinition.Notification)
    assertEquals(methods("store/reset").result, RpcResultDefinition.Null)
    // a tag $ref
    assertEquals(methods("pets.create").getTag, "pets")
    assertEquals(methods("ping").getTag, "Default")
    assertEquals(
      definition.rpcErrors,
      List(RpcErrorDefinition(-32001, "Pet not found"), RpcErrorDefinition(-32050, "Busy"))
    )
    assertEquals(definition.servers, List("http://localhost:8181/rpc"))
    assertEquals(definition.namedSchemaDefinitions.defs.map(_.name).toSet, Set("Pet", "PetStatus", "Unused"))
  }

  test("is detected as OpenRPC, not as JSON Schema") {
    assert(OpenRpcDefinition.isInput(featuresUrl))
    assert(!OpenApiDefinition.isJsonSchemaInput(featuresUrl))
    assert(!OpenRpcDefinition.isInput(TestUtils.getResourceUrl("petstore.json")))
  }

  test("only the Ekser backends take OpenRPC, and only OpenRPC") {
    val folder = Files.createTempDirectory("openapi4s-openrpc-invalid")
    def writer(url: String, framework: String, client: String, models: String = "tupson") =
      OpenApiWriter(OpenApiWriter.Config(url, folder, "x", models, framework, client = client))
    interceptMessage[RuntimeException]("OpenRPC input supports only --framework ekser, not 'sharaf'.") {
      writer(featuresUrl, "sharaf", "none")
    }
    interceptMessage[RuntimeException]("OpenRPC input supports only --client ekser, not 'sttp'.") {
      writer(featuresUrl, "none", "sttp")
    }
    interceptMessage[RuntimeException]("Ekser servers and clients need --models tupson.") {
      writer(featuresUrl, "ekser", "none", models = "circe")
    }
    interceptMessage[RuntimeException]("--framework ekser and --client ekser need an OpenRPC document as input.") {
      writer(TestUtils.getResourceUrl("petstore.json"), "ekser", "none")
    }
  }

  test("tag filters select servers, clients and the models they use") {
    val folder = Files.createTempDirectory("openapi4s-openrpc-tags")
    OpenApiWriter(
      OpenApiWriter.Config(
        featuresUrl,
        folder,
        "features",
        "tupson",
        "ekser",
        client = "ekser",
        tags = Some(List("pets"))
      )
    ).write()
    assertEquals(
      CompilationTestUtils.listScalaFiles(folder.resolve("features/servers")),
      List("Errors.scala", "PetsServer.scala")
    )
    assertEquals(
      CompilationTestUtils.listScalaFiles(folder.resolve("features/models")),
      List("Pet.scala", "PetStatus.scala")
    )
  }

  test("regeneration keeps implemented methods and adds new ones") {
    val folder = Files.createTempDirectory("openapi4s-openrpc-regen")
    val spec = folder.resolve("spec.json")
    Files.writeString(spec, Files.readString(Paths.get(new java.net.URI(featuresUrl))))
    def generate(): Unit =
      OpenApiWriter(OpenApiWriter.Config(spec.toString, folder.resolve("src"), "features", "tupson", "ekser")).write()
    generate()
    val server = folder.resolve("src/features/servers/PetsServer.scala")
    val stub = """throw RpcException(RpcError.notImplemented("TODO: return Pet"))"""
    assert(Files.readString(server).contains(stub))
    Files.writeString(server, Files.readString(server).replace(stub, "RpcResult(Pet(params.petId, \"Rex\"))"))

    Files.writeString(
      spec,
      Files
        .readString(spec)
        .replace(
          """"methods": [""",
          """"methods": [
            { "name": "pets/count", "tags": [{ "name": "pets" }], "params": [], "result": { "name": "n", "schema": { "type": "integer" } } },"""
        )
    )
    generate()
    val updated = Files.readString(server)
    assert(updated.contains("RpcResult(Pet(params.petId, \"Rex\"))"), updated)
    assert(!updated.contains(stub), updated)
    assert(updated.contains("case \"pets/count\" =>"), updated)
    generate()
    assertEquals(Files.readString(server), updated)
  }

  test("Ekser servers and clients compile and talk over a Unix socket") {
    val folder = Files.createTempDirectory("openapi4s-openrpc-features")
    OpenApiWriter(OpenApiWriter.Config(featuresUrl, folder, "features", "tupson", "ekser", client = "ekser")).write()
    copyResource("/openrpc_features_check.scala", folder.resolve("OpenRpcFeaturesCheck.scala"))
    CompilationTestUtils.runGenerated(folder, "3.9.0", ekserDeps, "OpenRpcFeaturesCheck", snapshots)
  }

  test("the official OpenRPC examples compile") {
    val folder = Files.createTempDirectory("openapi4s-openrpc-examples")
    List("petstore", "petstore-expanded", "params-by-name-petstore", "simple-math").foreach { name =>
      OpenApiWriter(
        OpenApiWriter.Config(
          TestUtils.getResourceUrl(s"openrpc/$name-openrpc.json"),
          folder,
          name.replace("-", ""),
          "tupson",
          "ekser",
          client = "ekser"
        )
      ).write()
    }
    CompilationTestUtils.compileGenerated(folder, "3.9.0", ekserDeps, snapshots)
  }

  private def copyResource(resource: String, target: Path): Unit = {
    val in = getClass.getResourceAsStream(resource)
    try Files.copy(in, target, StandardCopyOption.REPLACE_EXISTING)
    finally in.close()
  }
}
