import ba.sake.tupson.{given, *}
import inlinebodies.clients.ContactsClient

object InlineBodiesCheck {
  def main(args: Array[String]): Unit = {
    val client = new ContactsClient("http://localhost")

    // oneOf string|integer path param and anyOf query param are plain Strings
    val get = client.getContact("123", Some("k"))
    assert(get.uri.toString == "http://localhost/contacts/123?key=k", get.uri.toString)

    // inline request body is a named tuple, missing Option fields are written and read back as None
    type ContactReq = (
        email: String,
        listIds: Option[Seq[Long]],
        updateEnabled: Option[Boolean],
        kind: Option["person" | "company"],
        // nullable oneOf members: nullability goes outside the union
        externalId: Option[String | Long]
    )
    val body: ContactReq =
      (email = "a@b.c", listIds = None, updateEnabled = Some(true), kind = Some("company"), externalId = Some(5L))
    val json = body.toJson()
    assert(json.contains("\"email\":\"a@b.c\"") && json.contains("\"kind\":\"company\"") && json.contains("\"externalId\":5"), json)
    val parsed = """{"email":"x@y.z"}""".parseJson[ContactReq]
    assert(parsed.email == "x@y.z" && parsed.listIds.isEmpty && parsed.kind.isEmpty, parsed)
    client.createContact(body)

    // allOf of a $ref and an inline object is flattened into one named tuple
    type ContactRes = (id: Long, email: Option[String], listIds: Option[Seq[Long]])
    val res = """{"id":1,"listIds":[2]}""".parseJson[ContactRes]
    assert(res.id == 1L && res.email.isEmpty && res.listIds.contains(Seq(2L)), res)

    // a oneOf of anonymous objects can't be told apart at runtime, so it falls back to Json
    client.addContactsToList(1L, """{"ids":[1]}""".parseJson[Json])
  }
}
