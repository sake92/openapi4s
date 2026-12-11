import ba.sake.tupson.*
import example.models.*

object AdditionalPropertiesCheck {
  private def roundTrip[T: JsonRW](json: String): T = {
    val value = json.parseJson[T]
    val written = value.toJson()
    assert(written.parseJson[Json] == json.parseJson[Json], s"Expected $json, got $written")
    assert(written.parseJson[T] == value)
    value
  }

  def main(args: Array[String]): Unit = {
    val settings = roundTrip[Settings]("""{"theme":"dark","fontSize":14}""")
    assert(settings.additionalProperties == Map("fontSize" -> Json.Num("14")), settings)

    val open = roundTrip[Open]("""{"name":"x","beta":{"on":true},"tags":["a"]}""")
    assert(open.additionalProperties.keySet == Set("beta", "tags"), open)
    assert(roundTrip[Open]("""{"name":"y"}""").additionalProperties.isEmpty)

    val clash = roundTrip[Clash]("""{"additionalProperties":"named","other":1}""")
    assert(clash.additionalProperties == Patch.Set("named"), clash)
    assert(clash._additionalProperties == Map("other" -> Json.Num("1")), clash)

    val pet = roundTrip[Pet]("""{"kind":"Cat","name":"Milo","lives":9}""")
    assert(pet.asInstanceOf[Cat].additionalProperties == Map("lives" -> Json.Num("9")), pet)

    val extended = roundTrip[Extended]("""{"id":"1","label":"l","extra":true}""")
    assert(extended.additionalProperties == Map("extra" -> Json.Bool(true)), extended)

    println("additionalProperties OK")
  }
}
