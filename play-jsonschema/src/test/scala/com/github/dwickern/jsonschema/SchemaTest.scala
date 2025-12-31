package com.github.dwickern.jsonschema

import com.github.dwickern.jsonschema.Schema.annotations.*
import com.github.dwickern.jsonschema.Schema.{IntegerSchema, ObjectSchema}
import com.github.dwickern.jsonschema.SchemaTestSupport.*
import io.swagger.annotations.ApiModelProperty.AccessMode
import io.swagger.annotations.{ApiModel, ApiModelProperty}
import org.scalactic.Prettifier
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers.*
import play.api.libs.json.*
import play.api.libs.json.Json.{arr, obj}

import java.util.UUID
import scala.collection.immutable.TreeSet

class SchemaTest extends AnyFunSuite {

  test("string") {
    val string = Schema.of[String]
    string should beValidJsonSchema
    string.toJson should === (obj("type" -> "string"))
  }

  test("int") {
    val int = Schema.of[Int]
    int should beValidJsonSchema
    int.toJson should === (obj("type" -> "integer", "format" -> "int32"))
  }

  test("long") {
    val long = Schema.of[Long]
    long should beValidJsonSchema
    long.toJson should === (obj("type" -> "integer", "format" -> "int64"))
  }

  test("short") {
    val short = Schema.of[Short]
    short should beValidJsonSchema
    short.toJson should === (obj("type" -> "integer", "format" -> "int32", "minimum" -> Short.MinValue, "maximum" -> Short.MaxValue))
  }

  test("double") {
    val double = Schema.of[Double]
    double should beValidJsonSchema
    double.toJson should === (obj("type" -> "number", "format" -> "double"))
  }

  test("uuid") {
    val uuid = Schema.of[UUID]
    uuid should beValidJsonSchema
    uuid.toJson should === (obj("type" -> "string", "format" -> "uuid"))
  }

  test("uri") {
    val uri = Schema.of[java.net.URI]
    uri should beValidJsonSchema
    uri.toJson should === (obj("type" -> "string", "format" -> "uri"))
  }

  test("date-time") {
    val offsetDateTime = Schema.of[java.time.OffsetDateTime]
    offsetDateTime should beValidJsonSchema
    offsetDateTime.toJson should === (obj("type" -> "string", "format" -> "date-time"))
  }

  test("duration") {
    val duration = Schema.of[java.time.Duration]
    duration should beValidJsonSchema
    duration.toJson should === (obj("type" -> "string", "format" -> "duration"))
  }

  test("tuple") {
    val tuple3 = Schema.of[(String, Int, UUID)]
    tuple3 should beValidJsonSchema
    tuple3.toJson should === (obj(
      "type" -> "array",
      "minItems" -> 3,
      "maxItems" -> 3,
      "prefixItems" -> arr(
        obj("type" -> "string"),
        obj("type" -> "integer", "format" -> "int32"),
        obj("type" -> "string", "format" -> "uuid"),
      ),
    ))

    val json = arr("foo", 42)
    json should beValidForCodec[(String, Int)]
    json should beValidForSchema[(String, Int)]
    json should not (beValidForCodec[(Int, String)])
    json should not (beValidForSchema[(Int, String)])
  }

  test("numeric validation") {
    val int1to99 = Schema.of[Int].minimum(1).maximum(99)
    int1to99 should beValidJsonSchema
    int1to99.toJson should === (obj(
      "type" -> "integer",
      "format" -> "int32",
      "minimum" -> 1,
      "maximum" -> 99,
    ))

    val floatGt1 = Schema.of[Float].exclusiveMinimum(1.0f)
    floatGt1 should beValidJsonSchema
    floatGt1.toJson should === (obj(
      "type" -> "number",
      "format" -> "float",
      "exclusiveMinimum" -> 1.0f,
    ))
  }

  test("array types") {
    Schema.of[Array[String]].toJson should === (obj(
      "type" -> "array",
      "items" -> obj("type" -> "string"),
    ))
    Schema.of[List[Float]].toJson should === (obj(
      "type" -> "array",
      "items" -> obj(
        "type" -> "number",
        "format" -> "float",
      ),
    ))

    val json = arr(UUID.randomUUID(), UUID.randomUUID())
    json should beValidForCodec[Vector[UUID]]
    json should beValidForSchema[Vector[UUID]]
  }

  test("set types") {
    Schema.of[Set[UUID]].toJson should === (obj(
      "type" -> "array",
      "items" -> obj(
        "type" -> "string",
        "format" -> "uuid",
      ),
      "uniqueItems" -> true,
    ))

    Schema.of[TreeSet[String]].toJson should === (obj(
      "type" -> "array",
      "items" -> obj("type" -> "string"),
      "uniqueItems" -> true,
    ))

    val json = arr("foo", "bar")
    json should beValidForCodec[TreeSet[String]]
    json should beValidForSchema[TreeSet[String]]

    withClue("(play-json will accept duplicates)") {
      val jsonWithDuplicates = arr("foo", "foo")
      jsonWithDuplicates should beValidForCodec[Set[String]]
      jsonWithDuplicates should not (beValidForSchema[Set[String]])
    }
  }

  test("string-keyed map types") {
    Schema.of[Map[String, Boolean]].toJson should === (obj(
      "type" -> "object",
      "additionalProperties" -> obj("type" -> "boolean"),
    ))

    val schema = Schema.of[Map[String, Seq[Int]]]
    schema should beValidJsonSchema
    schema.toJson should === (obj(
      "type" -> "object",
      "additionalProperties" -> obj(
        "type" -> "array",
        "items" -> obj(
          "type" -> "integer",
          "format" -> "int32",
        ),
      ),
    ))

    val json = obj("foo" -> arr(1, 2, 3))
    json should beValidForCodec[Map[String, Seq[Int]]]
    json should beValidForSchema[Map[String, Seq[Int]]]

    withClue("(only Map is supported)") {
      assertTypeError("""
        Format.of[scala.collection.immutable.ListMap[String, String]]
      """)
      assertTypeError("""
        Schema.of[scala.collection.immutable.ListMap[String, String]]
      """)
    }
  }

  test("arbitrary-keyed map types") {
    case class Name(value: String)
    object Name {
      given KeyReads[Name] = v => JsSuccess(Name(v))
      given KeyWrites[Name] = _.value
      given Schema[Name] = Schema.of[String].as[Name]
      given Format[Name] = Format.of[String].bimap(Name(_), _.value)
    }

    case class Person(name: Name)
    object Person {
      given Format[Person] = Json.format
      given Schema[Person] = Schema.derived
    }

    val schema = Schema.of[Map[Name, Person]]
    schema should beValidJsonSchema
    schema.toJson should === (obj(
      "type" -> "object",
      "additionalProperties" -> obj(
        "type" -> "object",
        "properties" -> obj(
          "name" -> obj("type" -> "string"),
        ),
        "required" -> arr("name"),
      ),
    ))

    val json = obj(
      "jdoe" -> obj("name" -> "John Doe"),
      "mjane" -> obj("name" -> "Mary Jane"),
    )
    json should beValidForCodec[Map[Name, Person]]
    json should beValidForSchema[Map[Name, Person]]
  }

  test("scala.Enumeration") {
    object Color extends Enumeration {
      val Red = Value("red")
      val Blue = Value("blue")
      val Green = Value("green")

      given Format[Value] = Json.formatEnum(this)
      given Schema[Value] = Schema.enumSchema(this)
        .example(Red)
    }
    val actual = Schema.of[Color.Value]
    actual should beValidJsonSchema

    val expectedJson = obj(
      "type" -> "string",
      "enum" -> arr("red", "blue", "green"),
      "examples" -> arr("red"),
    )
    actual.toJson should === (expectedJson)

    val red = JsString("red")
    red should beValidForCodec[Color.Value]
    red should beValidForSchema[Color.Value]

    val brown = JsString("brown")
    brown should not (beValidForCodec[Color.Value])
    brown should not (beValidForSchema[Color.Value])
  }

  test("derived case class") {
    class NoSchema
    case class User(id: Int, name: String)

    given OFormat[User] = Json.format
    given actual: ObjectSchema[User] = Schema.derived

    val expected = Schema.ObjectSchema[User]
      .property("id", Schema.of[Int], required = true)
      .property("name", Schema.of[String], required = true)

    actual should === (expected)
    actual should beValidJsonSchema

    val expectedJsonSchema = obj(
      "type" -> "object",
      "properties" -> obj(
        "id" -> obj("type" -> "integer", "format" -> "int32"),
        "name" -> obj("type" -> "string"),
      ),
      "required" -> arr("id", "name"),
    )
    actual.toJson should === (expectedJsonSchema)

    val json = obj("id" -> 1, "name" -> "test")
    json should beValidForCodec[User]
    json should beValidForSchema[User]
  }

  test("derived empty object") {
    case object Obj

    given OFormat[Obj.type] = Json.format
    given actual: ObjectSchema[Obj.type] = Schema.derived

    actual should beValidJsonSchema
    actual.toJson should === (obj("type" -> "object"))

    val empty = JsObject.empty
    empty should beValidForCodec[Obj.type]
    empty should beValidForSchema[Obj.type]

    val additional = obj("ignored" -> "whatever")
    additional should beValidForCodec[Obj.type]
    additional should beValidForSchema[Obj.type]

    withClue("(play-json will validate any value)") {
      val string = JsString("test")
      string should beValidForCodec[Obj.type]
      string should not (beValidForSchema[Obj.type])
    }
  }

  test("derived case class with optional properties") {
    case class User(id: Int, name: Option[String], disabled: Boolean = false)

    given OFormat[User] = Json.format
    given actual: ObjectSchema[User] = Schema.derived

    val expected = Schema.ObjectSchema[User]
      .property("id", Schema.of[Int], required = true)
      .property("name", Schema.of[String].nullable, required = false)
      .property("disabled", Schema.of[Boolean].nullable, required = false)

    actual should === (expected)
    actual should beValidJsonSchema

    val jsonUndefined = obj("id" -> 123)
    jsonUndefined should beValidForSchema[User]
    jsonUndefined should beValidForCodec[User]

    val jsonNull = obj("id" -> 123, "name" -> JsNull, "disabled" -> JsNull)
    jsonNull should beValidForSchema[User]
    jsonNull should beValidForCodec[User]
  }

  ignore("derived case class with recursive members") {
    case class Rec(name: String, inner: Option[Rec])

    // TODO
//    given OFormat[Rec] = Json.format
//    given actual: ObjectSchema[Rec] = Schema.derived
//
//    actual should beValidJsonSchema
//    actual.toJson should === (obj(
//      "type" -> "object",
//    ))
//
//    val json = obj(
//      "name" -> "first",
//      "inner" -> obj(
//        "name" -> "second",
//        "inner" -> obj(
//          "name" -> "third",
//        ),
//      ),
//    )
//    json should beValidForSchema[Rec]
//    json should beValidForCodec[Rec]
  }

  ignore("derived case class with generic type param") {
    case class Foo[T](name: String, value: T)

    // TODO
//    given [T: Format]: OFormat[Foo[T]] = Json.format
//    given [T: Schema]: ObjectSchema[Foo[T]] = Schema.derived
//
//    val json = obj("name" -> "test", "value" -> 123)
//    json should beValidForSchema[Foo[Int]]
//    json should beValidForCodec[Foo[Int]]
  }

  test("derived case class with schema annotations") {
    @title("User")
    @example(User(id = 1, name = "John Smith", email = Some("jsmith@example.com")))
    case class User(
      @description("Unique ID")
      @readOnly
      id: Int,

      @description("User name")
      @example("John Smith")
      @example("Jane Doe")
      name: String,

      @format("email")
      @encodedExample("user@example.com")
      email: Option[String],

      @default(false)
      disabled: Boolean = false,

      @hidden
      notes: List[String] = Nil,
    )

    given OFormat[User] = Json.format
    given actual: ObjectSchema[User] = Schema.derived
    val expected = Schema.ObjectSchema[User]
      .property("id", Schema.of[Int].description("Unique ID").readOnly, required = true)
      .property("name", Schema.of[String].description("User name").example("John Smith").example("Jane Doe"), required = true)
      .property("email", Schema.of[String].nullable.format("email").encodedExample("user@example.com"), required = false)
      .property("disabled", Schema.of[Boolean].nullable.default(false), required = false)
      .title("User")
      .example(User(id = 1, name = "John Smith", email = Some("jsmith@example.com")))

    actual should === (expected)
    actual should beValidJsonSchema

    val json = Json.toJson(User(1, "test", Some("test@example.com")))
    json should beValidForCodec[User]
    json should beValidForSchema[User]
  }

  test("derived case class with swagger annotations") {
    @ApiModel("User")
    case class User(
      @ApiModelProperty(value = "Unique ID", accessMode = AccessMode.READ_ONLY)
      id: Int,

      @ApiModelProperty(value = "User name", example = "John Smith")
      name: String,

      disabled: Boolean = false,

      @ApiModelProperty(hidden = true)
      notes: List[String] = Nil,
    )
    given OFormat[User] = Json.format
    given actual: ObjectSchema[User] = Schema.derived

    val expected = Schema.ObjectSchema[User]
      .property("id", Schema.of[Int].description("Unique ID").readOnly, required = true)
      .property("name", Schema.of[String].description("User name").encodedExample("John Smith"), required = true)
      .property("disabled", Schema.of[Boolean].nullable, required = false)
      .title("User")

    actual should === (expected)
    actual should beValidJsonSchema

    val json = Json.toJson(User(1, "test"))
    json should beValidForCodec[User]
    json should beValidForSchema[User]
  }

  test("derived case class with jackson annotations") {
    import com.fasterxml.jackson.annotation.{JsonIgnore, JsonProperty}

    case class User(
      @JsonProperty(access = JsonProperty.Access.READ_ONLY)
      id: Int,

      name: String,

      @JsonProperty(defaultValue = "false")
      disabled: Boolean = false,

      @JsonIgnore
      notes: List[String] = Nil,
    )
    given OFormat[User] = Json.format
    given actual: ObjectSchema[User] = Schema.derived

    val expected = Schema.ObjectSchema[User]
      .property("id", Schema.of[Int].readOnly, required = true)
      .property("name", Schema.of[String], required = true)
      .property("disabled", Schema.of[Boolean].nullable.encodedDefault("false"), required = false)

    actual should === (expected)
    actual should beValidJsonSchema

    val json = Json.toJson(User(1, "Test"))
    json should beValidForCodec[User]
    json should beValidForSchema[User]
  }

  test("derived case class with jaxb annotations") {
    case class User(
      id: Int,

      @javax.xml.bind.annotation.XmlElement(defaultValue = "test")
      name: String = "test",

      @jakarta.xml.bind.annotation.XmlElement(defaultValue = "false")
      disabled: Boolean = false,
    )
    given OFormat[User] = Json.format
    given actual: ObjectSchema[User] = Schema.derived

    val expected = Schema.ObjectSchema[User]
      .property("id", Schema.of[Int], required = true)
      .property("name", Schema.of[String].nullable.encodedDefault("test"), required = false)
      .property("disabled", Schema.of[Boolean].nullable.encodedDefault("false"), required = false)

    actual should === (expected)
    actual should beValidJsonSchema

    val json = Json.toJson(User(1))
    json should beValidForCodec[User]
    json should beValidForSchema[User]
  }

  test("@annotations.deprecated") {
    @deprecated
    case class Deprecated(@deprecated value: Int)

    given actual: ObjectSchema[Deprecated] = Schema.derived
    val expected = ObjectSchema[Deprecated]
      .deprecated
      .property("value", Schema.of[Int].deprecated, required = true)

    actual should === (expected)
    actual should beValidJsonSchema
  }

  test("@scala.deprecated") {
    @scala.deprecated
    case class Deprecated(@scala.deprecated value: Int)

    given actual: ObjectSchema[Deprecated] = Schema.derived
    val expected = ObjectSchema[Deprecated]
      .deprecated
      .property("value", Schema.of[Int].deprecated, required = true)

    actual should === (expected)
    actual should beValidJsonSchema
  }

  test("@java.lang.Deprecated") {
    @java.lang.Deprecated
    case class Deprecated(@java.lang.Deprecated value: Int)

    given actual: ObjectSchema[Deprecated] = Schema.derived
    val expected = ObjectSchema[Deprecated]
      .deprecated
      .property("value", Schema.of[Int].deprecated, required = true)

    actual should === (expected)
    actual should beValidJsonSchema
  }

  test("custom array type") {
    import cats.data.NonEmptyList

    given [A: Reads]: Reads[NonEmptyList[A]] =
      Reads.of[List[A]]
        .map(NonEmptyList.fromList)
        .flatMapResult {
          case Some(nonempty) => JsSuccess(nonempty)
          case None => JsError("Expected non-empty array value")
        }
    given [A: Writes]: Writes[NonEmptyList[A]] = Writes.of[List[A]].contramap(_.toList)
    given [A: Schema]: Schema[NonEmptyList[A]] = Schema.of[List[A]].minItems(1).as[NonEmptyList[A]]

    val format = Format.of[NonEmptyList[Int]]
    val schema = Schema.of[NonEmptyList[Int]]
      .example(NonEmptyList.of(1, 2, 3))

    val expectedJson = obj(
      "type" -> "array",
      "minItems" -> 1,
      "items" -> obj("type" -> "integer", "format" -> "int32"),
      "examples" -> arr(
        arr(1, 2, 3),
      ),
    )
    schema.toJson should === (expectedJson)
    schema should beValidJsonSchema

    val emptyJson = JsArray.empty
    emptyJson should not (beValidForCodec[NonEmptyList[Int]])
    emptyJson should not (beValidForSchema[NonEmptyList[Int]])

    val single = arr(1)
    single should beValidForCodec[NonEmptyList[Int]]
    single should beValidForSchema[NonEmptyList[Int]]
  }

  test("custom numeric type") {
    import eu.timepit.refined.api.{RefType, Refined, Validate}
    import eu.timepit.refined.numeric.Positive

    given [T: Reads, P, F[_, _]: RefType](using Validate[T, P]): Reads[F[T, P]] =
      Reads.of[T].flatMapResult { result =>
        RefType[F].refine[P](result) match {
          case Right(value) => JsSuccess(value)
          case Left(error) => JsError(error)
        }
      }
    given [T: Writes, P, F[_, _]: RefType]: Writes[F[T, P]] =
      Writes.of[T].contramap(RefType[F].unwrap)

    type PositiveShort = Short Refined Positive

    // not possible to derive Refined validation rules without a macro
    given schema: IntegerSchema[PositiveShort] = Schema.of[Short].exclusiveMinimum(0).example(42).as[PositiveShort]

    val expectedJsonSchema = obj(
      "type" -> "integer",
      "format" -> "int32",
      "exclusiveMinimum" -> 0,
      "maximum" -> Short.MaxValue,
      "examples" -> arr(42),
    )
    schema.toJson should === (expectedJsonSchema)
    schema should beValidJsonSchema

    val one = JsNumber(1)
    one should beValidForCodec[PositiveShort]
    one should beValidForSchema[PositiveShort]

    val zero = JsNumber(0)
    zero should not (beValidForCodec[PositiveShort])
    zero should not (beValidForSchema[PositiveShort])
  }

  test("custom const value") {
    given Reads[42] = Reads.of[Int].collect(JsonValidationError("Expected 42")) { case 42 => 42 }
    given Writes[42] = Format.of[Int].contramap(identity)
    given schema: IntegerSchema[42] = Schema.of[Int].constValue(42).as[42]

    JsNumber(42) should beValidForCodec[42]
    JsNumber(42) should beValidForSchema[42]
    JsNumber(78) should not (beValidForCodec[42])
    JsNumber(78) should not (beValidForSchema[42])
  }

  test("toString") {
    val schema = Schema.of[String]

    val expected = """Schema({"type":"string"})"""
    val actual = schema.toString
    Prettifier.default(schema) should === (expected)
  }
}
