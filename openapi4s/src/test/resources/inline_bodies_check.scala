import ba.sake.tupson.{given, *}
import inlinebodies.clients.ContactsClient

object InlineBodiesCheck {
  def main(args: Array[String]): Unit = {
    val client = new ContactsClient("http://localhost")

    // oneOf string|integer path param and anyOf query param are plain Strings
    val get = client.getContact("123", Some("k"))
    assert(get.uri.toString == "http://localhost/contacts/123?key=k", get.uri.toString)

    // inline request body is a named tuple; keys that may be left out are Patch, so unset ones are omitted
    type ContactReq = (
        email: String,
        listIds: Patch[Seq[Long]],
        updateEnabled: Patch[Boolean],
        kind: Patch["person" | "company"],
        // nullable oneOf members: nullability goes outside the union
        externalId: Patch[Option[String | Long]]
    )
    val body: ContactReq = (
      email = "a@b.c",
      listIds = Patch.Keep,
      updateEnabled = Patch.Set(true),
      kind = Patch.Set("company"),
      externalId = Patch.Set(Some(5L))
    )
    val json = body.toJson()
    assert(json == """{"email":"a@b.c","updateEnabled":true,"kind":"company","externalId":5}""", json)
    val clearing: ContactReq = (
      email = "a@b.c",
      listIds = Patch.Keep,
      updateEnabled = Patch.Keep,
      kind = Patch.Keep,
      externalId = Patch.Set(None)
    )
    val cleared = clearing.toJson()
    assert(cleared == """{"email":"a@b.c","externalId":null}""", cleared)
    val parsed = """{"email":"x@y.z","externalId":null}""".parseJson[ContactReq]
    assert(
      parsed.email == "x@y.z" && parsed.listIds == Patch.Keep && parsed.kind == Patch.Keep &&
        parsed.externalId == Patch.Set(None),
      parsed
    )
    client.createContact(body)

    // allOf of a $ref and an inline object is flattened into one named tuple
    type ContactRes = (id: Long, email: Patch[String], listIds: Patch[Seq[Long]])
    val res = """{"id":1,"listIds":[2]}""".parseJson[ContactRes]
    assert(res.id == 1L && res.email == Patch.Keep && res.listIds == Patch.Set(Seq(2L)), res)

    // a oneOf of anonymous objects can't be told apart at runtime, so it falls back to Json
    client.addContactsToList(1L, """{"ids":[1]}""".parseJson[Json])
  }
}
