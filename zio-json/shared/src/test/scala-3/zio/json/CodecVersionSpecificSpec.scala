package zio.json

import zio.test.Assertion._
import zio.test._

import scala.collection.immutable

object CodecVersionSpecificSpec extends ZIOSpecDefault {
  val spec: Spec[Environment, Any] =
    suite("CodecVersionSpecific")(
      test("ArraySeq") {
        val jsonStr  = """["5XL","2XL","XL"]"""
        val expected = immutable.ArraySeq("5XL", "2XL", "XL")
        assert(jsonStr.fromJson[immutable.ArraySeq[String]])(isRight(equalTo(expected)))
      },
      test("Derives for a product type") {
        assertZIO(typeCheck {
          """
          case class Foo(bar: String) derives JsonCodec

          Foo("bar").toJson.fromJson[Foo]
        """
        })(isRight(anything))
      },
      test("Derives for a sum type") {
        assertZIO(typeCheck {
          """
          enum Foo derives JsonCodec:
            case Bar
            case Baz(baz: String)
            case Qux(foo: Foo)

          (Foo.Qux(Foo.Bar): Foo).toJson.fromJson[Foo]
        """
        })(isRight(anything))
      },
      test("Derives and encodes for a union of string-based literals") {
        case class Foo(aOrB: "A" | "B", optA: Option["A"]) derives JsonCodec

        assertTrue(Foo("A", Some("A")).toJson.fromJson[Foo] == Right(Foo("A", Some("A"))))
      },
      test("Custom codec for union of standard types using an internal API") {
        import zio.json.internal._

        type Value = Null | String | Int | Boolean

        final case class MyDomain(v: Value)

        object MyDomain:
          given JsonCodec[MyDomain] = new JsonCodec[MyDomain](
            (a: MyDomain, indent: Option[Int], out: Write) =>
              a.v match {
                case i: Int     => SafeNumbers.write(i, out)
                case b: Boolean => out.write(if (b) "true" else "false")
                case s: String  => JsonEncoder.string.unsafeEncode(s, indent, out)
                case null       => out.write("null")
              },
            (trace: List[JsonError], in: RetractReader) =>
              new MyDomain({
                val c = in.nextNonWhitespace()
                if (c == '"') {
                  in.retract()
                  Lexer.string(trace, in).toString
                } else if (c == 't' && in.readChar() == 'r' && in.readChar() == 'u' && in.readChar() == 'e') {
                  true
                } else if (
                  c == 'f' && in.readChar() == 'a' && in.readChar() == 'l' && in.readChar() == 's' && in
                    .readChar() == 'e'
                ) {
                  false
                } else if (c == 'n' && in.readChar() == 'u' && in.readChar() == 'l' && in.readChar() == 'l') {
                  null
                } else {
                  in.retract()
                  Lexer.int(trace, in)
                }
              })
          )

        assertTrue(
          List(MyDomain("xxx"), MyDomain(777), MyDomain(true), MyDomain(false), MyDomain(null)).toJson
            .fromJson[List[MyDomain]] ==
            Right(List(MyDomain("xxx"), MyDomain(777), MyDomain(true), MyDomain(false), MyDomain(null)))
        )
      },
      // config is passed explicitly, not as a given: a given in scope would hide the bug
      test("gen(using config) applies config to derived sealed trait subtypes") {
        sealed trait Shape
        case class Circle(radiusInMeters: Double) extends Shape

        val config = JsonCodecConfiguration(fieldNameMapping = SnakeCase)
        val codec  = DeriveJsonCodec.gen[Shape](using config)
        val json   = """{"Circle":{"radius_in_meters":1.5}}"""
        assertTrue(
          codec.encoder.encodeJson(Circle(1.5), None) == json,
          codec.decoder.decodeJson(json) == Right(Circle(1.5))
        )
      },
      test("gen(using config) applies config to derived case-class field types") {
        case class Size(widthInMeters: Double)
        case class Box(outerSize: Size)

        val config = JsonCodecConfiguration(fieldNameMapping = SnakeCase)
        val codec  = DeriveJsonCodec.gen[Box](using config)
        val json   = """{"outer_size":{"width_in_meters":2.0}}"""
        assertTrue(
          codec.encoder.encodeJson(Box(Size(2.0)), None) == json,
          codec.decoder.decodeJson(json) == Right(Box(Size(2.0)))
        )
      },
      test("gen(using config) applies config to a named tuple field") {
        case class Person(fullName: (firstName: String, lastName: String))

        val config = JsonCodecConfiguration(fieldNameMapping = SnakeCase)
        val codec  = DeriveJsonCodec.gen[Person](using config)
        val person = Person((firstName = "Ada", lastName = "Lovelace"))
        val json   = """{"full_name":{"first_name":"Ada","last_name":"Lovelace"}}"""
        assertTrue(
          codec.encoder.encodeJson(person, None) == json,
          codec.decoder.decodeJson(json) == Right(person)
        )
      },
      test("gen(using config) applies config to a named tuple inside another named tuple") {
        case class Person(homeAddress: (streetName: String, geoPoint: (latDeg: Int, lonDeg: Int)))

        val config = JsonCodecConfiguration(fieldNameMapping = SnakeCase)
        val codec  = DeriveJsonCodec.gen[Person](using config)
        val person = Person((streetName = "Main", geoPoint = (latDeg = 1, lonDeg = 2)))
        val json   = """{"home_address":{"street_name":"Main","geo_point":{"lat_deg":1,"lon_deg":2}}}"""
        assertTrue(
          codec.encoder.encodeJson(person, None) == json,
          codec.decoder.decodeJson(json) == Right(person)
        )
      },
      test("gen(using config) applies config to named tuples inside a List, an Option and a Map") {
        case class Person(
          petNames: List[(petName: String)],
          bestFriend: Option[(friendName: String)],
          phoneNumbers: Map[String, (phoneNumber: Int)]
        )

        val config = JsonCodecConfiguration(fieldNameMapping = SnakeCase)
        val codec  = DeriveJsonCodec.gen[Person](using config)
        val person = Person(
          petNames = List((petName = "Rex")),
          bestFriend = Some((friendName = "Bob")),
          phoneNumbers = Map("home" -> (phoneNumber = 1))
        )
        val json =
          """{"pet_names":[{"pet_name":"Rex"}],"best_friend":{"friend_name":"Bob"},"phone_numbers":{"home":{"phone_number":1}}}"""
        assertTrue(
          codec.encoder.encodeJson(person, None) == json,
          codec.decoder.decodeJson(json) == Right(person)
        )
      },
      test("gen(using config) applies config to a named tuple field of a sealed trait subtype") {
        sealed trait Shape
        case class Circle(centerPoint: (xAxis: Int, yAxis: Int)) extends Shape

        val config = JsonCodecConfiguration(fieldNameMapping = SnakeCase)
        val codec  = DeriveJsonCodec.gen[Shape](using config)
        val circle = Circle((xAxis = 1, yAxis = 2))
        val json   = """{"Circle":{"center_point":{"x_axis":1,"y_axis":2}}}"""
        assertTrue(
          codec.encoder.encodeJson(circle, None) == json,
          codec.decoder.decodeJson(json) == Right(circle)
        )
      },
      test("gen(using config) applies config to a named tuple field even if another config is given") {
        case class Person(fullName: (firstName: String))

        given JsonCodecConfiguration = JsonCodecConfiguration(fieldNameMapping = KebabCase)

        val config = JsonCodecConfiguration(fieldNameMapping = SnakeCase)
        val codec  = DeriveJsonCodec.gen[Person](using config)
        val person = Person((firstName = "Ada"))
        val json   = """{"full_name":{"first_name":"Ada"}}"""
        assertTrue(
          codec.encoder.encodeJson(person, None) == json,
          codec.decoder.decodeJson(json) == Right(person)
        )
      },
      test("gen(using config) keeps the user's own codec of a named tuple field") {
        type Name = (firstName: String)
        case class Person(fullName: Name)

        given JsonCodec[Name] = JsonCodec.string.transform[Name](s => (firstName = s), _.firstName)

        val config = JsonCodecConfiguration(fieldNameMapping = SnakeCase)
        val codec  = DeriveJsonCodec.gen[Person](using config)
        val person = Person((firstName = "Ada"))
        val json   = """{"full_name":"Ada"}"""
        assertTrue(
          codec.encoder.encodeJson(person, None) == json,
          codec.decoder.decodeJson(json) == Right(person)
        )
      },
      test("a config passed to deriveJsonEncoder and deriveJsonDecoder applies to nested named tuples") {
        type Person = (homeAddress: (streetName: String))

        val config         = JsonCodecConfiguration(fieldNameMapping = SnakeCase)
        val encoder        = JsonEncoder.deriveJsonEncoder[Person](using config)
        val decoder        = JsonDecoder.deriveJsonDecoder[Person](using config)
        val person: Person = (homeAddress = (streetName = "Main"))
        val json           = """{"home_address":{"street_name":"Main"}}"""
        assertTrue(
          encoder.encodeJson(person, None) == json,
          decoder.decodeJson(json) == Right(person)
        )
      }
    )
}
