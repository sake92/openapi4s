package ba.sake.openapi4s

import scala.jdk.CollectionConverters._
import io.swagger.parser.OpenAPIParser
import io.swagger.v3.oas.models.media.StringSchema
import ba.sake.openapi4s.SchemaDefinition._
import ba.sake.openapi4s.EnumLiteral._

class SchemaDefinitionResolverSuite extends munit.FunSuite {

  test("SchemaDefinitionResolver should resolve petstore.json named schemas") {
    val openApiDefinition = OpenApiDefinition.parse(TestUtils.getResourceUrl("petstore.json"))
    assertEquals(
      openApiDefinition.namedSchemaDefinitions.defs.map(_.name),
      Seq("Pet", "Category", "Address", "User", "Order", "ApiResponse", "Tag", "Customer")
    )
    val petSchema = openApiDefinition.namedSchemaDefinitions.defs.find(_.name == "Pet").get
    assertEquals(
      petSchema,
      SchemaDefinition.Named(
        "Pet",
        Obj(
          List(
            SchemaProperty("id", Int64(None, None, None), required = false),
            SchemaProperty("name", Str(None, None, None, None)),
            SchemaProperty("category", Ref("Category"), required = false),
            SchemaProperty("photoUrls", Arr(Str(None, None, None, None), None, None, uniqueItems = false)),
            SchemaProperty("tags", Arr(Ref("Tag"), None, None, uniqueItems = false), required = false),
            SchemaProperty("status", Enum(List("available", "pending", "sold"), None), required = false)
          )
        )
      )
    )
  }

  test("SchemaDefinitionResolver should resolve oneOf.yaml named schemas") {
    val openApiDefinition = OpenApiDefinition.parse(TestUtils.getResourceUrl("oneOf.yaml"))
  }

  test("SchemaDefinitionResolver should resolve tupson_features.yaml named schemas") {
    val openApiDefinition = OpenApiDefinition.parse(TestUtils.getResourceUrl("tupson_features.yaml"))
    def named(name: String) = openApiDefinition.namedSchemaDefinitions.defs.find(_.name == name).get
    // anonymous objects stay Obj
    assertEquals(
      named("Container"),
      Named(
        "Container",
        Obj(
          List(
            SchemaProperty(
              "meta",
              Obj(
                List(
                  SchemaProperty("kind", Str(None, None, None, None)),
                  SchemaProperty("age", Int32(None, None, None))
                )
              )
            ),
            SchemaProperty(
              "nested",
              Obj(
                List(
                  SchemaProperty(
                    "inner",
                    Obj(List(SchemaProperty("x", Str(None, None, None, None))))
                  )
                )
              )
            ),
            SchemaProperty(
              "items",
              Arr(
                Obj(
                  List(
                    SchemaProperty("a", Int32(None, None, None)),
                    SchemaProperty("b", Str(None, None, None, None))
                  )
                ),
                None,
                None,
                uniqueItems = false
              )
            )
          )
        )
      )
    )
    // inline string enums
    assertEquals(
      named("WithEnum"),
      Named(
        "WithEnum",
        Obj(
          List(
            SchemaProperty("status", Enum(List("available", "pending", "sold"), None)),
            SchemaProperty("singleVal", Enum(List("only"), None))
          )
        )
      )
    )
    // integer and boolean enums
    assertEquals(
      named("WithIntEnum"),
      Named("WithIntEnum", Obj(List(SchemaProperty("num", EnumLiterals(List(IntValue(1), IntValue(2)), None)))))
    )
    assertEquals(
      named("WithBoolEnum"),
      Named(
        "WithBoolEnum",
        Obj(List(SchemaProperty("flag", EnumLiterals(List(BoolValue(true), BoolValue(false)), None))))
      )
    )
    // additionalProperties
    assertEquals(
      named("WithMap"),
      Named(
        "WithMap",
        Obj(
          List(
            SchemaProperty("extra", MapObj(Some(Str(None, None, None, None)))),
            SchemaProperty("freeForm", MapObj(None))
          )
        )
      )
    )
    // oneOf with/without discriminator
    assertEquals(
      named("Pet"),
      Named("Pet", OneOf(List(Ref("Cat"), Ref("Dog")), Some("pet_type")))
    )
    assertEquals(
      named("Animal"),
      Named("Animal", OneOf(List(Ref("Cat"), Ref("Dog")), None))
    )
    // anyOf
    assertEquals(
      named("AnyThing"),
      Named("AnyThing", AnyOf(List(Ref("Cat"), Ref("Dog"))))
    )
    // named non-string enum and named map
    assertEquals(
      named("Level"),
      Named("Level", EnumLiterals(List(IntValue(1), IntValue(2), IntValue(3)), None))
    )
    assertEquals(
      named("Tags"),
      Named("Tags", MapObj(Some(Str(None, None, None, None))))
    )
  }

  test("SchemaDefinitionResolver should resolve tupson_features_31.yaml named schemas") {
    val openApiDefinition = OpenApiDefinition.parse(TestUtils.getResourceUrl("tupson_features_31.yaml"))
    def named(name: String) = openApiDefinition.namedSchemaDefinitions.defs.find(_.name == name).get
    assertEquals(
      named("WithConst"),
      Named(
        "WithConst",
        Obj(
          List(
            SchemaProperty("kind", Const(StrValue("dog"), None)),
            SchemaProperty("count", Const(IntValue(5), None))
          )
        )
      )
    )
    assertEquals(
      named("Marker"),
      Named("Marker", Const(StrValue("abc"), None))
    )
  }

  test("resolveSchema(null) returns Unknown instead of NPE") {
    val resolver = new SchemaDefinitionResolver()
    assertEquals(resolver.resolveSchema(null, "ctx"), SchemaDefinition.Unknown())
  }

  test("string schema enum ignores null values") {
    val resolver = new SchemaDefinitionResolver()
    val schema = new StringSchema()
    schema.addEnumItemObject("open")
    schema.addEnumItemObject(null)
    assertEquals(resolver.resolveSchema(schema, "ctx"), SchemaDefinition.Enum(List("open"), None))
  }

  test("string schema enum with only null values falls back to Str") {
    val resolver = new SchemaDefinitionResolver()
    val schema = new StringSchema()
    schema.addEnumItemObject(null)
    assertEquals(resolver.resolveSchema(schema, "ctx"), SchemaDefinition.Str(None, None, None, None))
  }

  test("an optional nullable enum has one optionality level") {
    val openApiDefinition = OpenApiDefinition.parse(TestUtils.getResourceUrl("tupson_features_31.yaml"))
    val device = openApiDefinition.namedSchemaDefinitions.defs.find(_.name == "Device").get
    assertEquals(
      device,
      Named(
        "Device",
        Obj(List(SchemaProperty("devicePlatform", Opt(Enum(List("web", "mob"), None)), required = false)))
      )
    )
  }

  test("alias named schemas resolve to their underlying type at $ref sites") {
    val openApiDefinition = OpenApiDefinition.parse(TestUtils.getResourceUrl("aliases.yaml"))
    val thing = openApiDefinition.namedSchemaDefinitions.defs.find(_.name == "Thing").get
    assertEquals(
      thing,
      SchemaDefinition.Named(
        "Thing",
        Obj(
          List(
            SchemaProperty("id", Uuid(None), required = false),
            SchemaProperty("status", Enum(List("open"), None), required = false)
          )
        )
      )
    )
    val resBody = openApiDefinition.pathDefinitions.defs.head.resBody.get
    assertEquals(resBody, ResBodyDefinition(Uuid(None)))
  }

  test("named array schemas resolve to inline Arr at $ref sites") {
    val openApiDefinition = OpenApiDefinition.parse(TestUtils.getResourceUrl("arrays_alias.yaml"))
    assertEquals(
      openApiDefinition.namedSchemaDefinitions.defs.map(_.name),
      Seq("Holder")
    )
    val holder = openApiDefinition.namedSchemaDefinitions.defs.head
    assertEquals(
      holder,
      SchemaDefinition.Named(
        "Holder",
        Obj(List(SchemaProperty("tags", Arr(Str(None, None, None, None), None, None, false), required = false)))
      )
    )
  }

  test("oneOf with inline members is generated as a model, $refs stay Ref") {
    val openApiDefinition = OpenApiDefinition.parse(TestUtils.getResourceUrl("oneof_inline.yaml"))
    assertEquals(
      openApiDefinition.namedSchemaDefinitions.defs.map(_.name),
      Seq("InsecureSsl", "Config")
    )
    assertEquals(
      openApiDefinition.namedSchemaDefinitions.defs.find(_.name == "Config").get,
      SchemaDefinition.Named("Config", Obj(List(SchemaProperty("ssl", Ref("InsecureSsl"), required = false))))
    )
  }

  test("oneOf whose members are a subset of another oneOf still generates its own model") {
    val openApiDefinition = OpenApiDefinition.parse(TestUtils.getResourceUrl("oneof_subset.yaml"))
    val holder = openApiDefinition.namedSchemaDefinitions.defs.find(_.name == "Holder").get
    assertEquals(
      holder,
      SchemaDefinition.Named("Holder", Obj(List(SchemaProperty("orgRule", Ref("OrgRule"), required = false))))
    )
    // both oneOfs are generated as models (union type aliases)
    assertEquals(
      openApiDefinition.namedSchemaDefinitions.defs.map(_.name).filter(_.contains("Rule")),
      Seq("Rule", "OrgRule")
    )
  }

  test("media type without schema does not crash") {
    val openApiDefinition = OpenApiDefinition.parse(TestUtils.getResourceUrl("null_schema.yaml"))
    assertEquals(openApiDefinition.pathDefinitions.defs.head.resBody, None)
  }

}
