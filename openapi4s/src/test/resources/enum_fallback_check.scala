import ba.sake.tupson.*
import example.models.*

object EnumFallbackCheck {
  private def roundTrip[T: JsonRW](json: String): T = {
    val value = json.parseJson[T]
    val written = value.toJson()
    assert(written.parseJson[Json] == json.parseJson[Json], s"Expected $json, got $written")
    assert(written.parseJson[T] == value)
    value
  }

  def main(args: Array[String]): Unit = {
    // known values are unchanged
    assert(roundTrip[Color](""""red"""") == Color.red)
    assert(roundTrip[Status](""""Unknown"""") == Status.Unknown)
    assert(roundTrip[Shape]("""{"type":"Circle","radius":2}""") == Circle(2))

    // unknown values parse as the fallback case
    assert(""""purple"""".parseJson[Color] == Color.Unknown)
    assert(""""archived"""".parseJson[Status] == Status.Unknown2)

    // an unknown subtype keeps its discriminator value and fields, so it is written back unchanged
    val triangle = roundTrip[Shape]("""{"type":"Triangle","sides":3,"meta":{"a":[1]}}""")
    triangle match {
      case u: UnknownShape2 =>
        assert(u.`type` == "Triangle", u)
        assert(u.rest.keySet == Set("sides", "meta"), u)
      case other => throw AssertionError(s"Expected UnknownShape2, got $other")
    }

    val event = roundTrip[Event]("""{"rest":"Stopped","code":1}""")
    event match {
      case u: UnknownEvent =>
        assert(u.rest == "Stopped", u)
        assert(u.rest2 == Map("code" -> Json.Num("1")), u)
      case other => throw AssertionError(s"Expected UnknownEvent, got $other")
    }
  }
}
