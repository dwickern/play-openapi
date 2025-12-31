package com.github.dwickern.jsonschema

import com.fasterxml.jackson.databind.JsonNode
import com.fasterxml.jackson.databind.node.{ArrayNode, ObjectNode}
import com.github.dwickern.apispec.play.given
import play.api.libs.json.*
import sttp.apispec.{ExampleSingleValue, Pattern, SchemaFormat, SchemaLike, SchemaType, AnySchema as AAnySchema, Schema as ASchema}

import java.math.{BigDecimal as JBigDecimal, BigInteger as JBigInt}
import java.net.URI
import java.time.*
import java.util.{Locale, UUID}
import scala.annotation.{StaticAnnotation, implicitNotFound}

@implicitNotFound("Could not find a JSON Schema for type ${T}.")
sealed trait Schema[T] {
  protected type This[U] <: Schema[U]
  protected def underlying: SchemaLike
  protected def mapUnderlying(f: ASchema => ASchema): This[T]

  def as[U]: This[U]

  def toSchemaLike: SchemaLike = underlying
  def toSchema: ASchema = underlying match {
    case schema: ASchema => schema
    case AAnySchema.Anything => ASchema.Empty
    case AAnySchema.Nothing => ASchema.Nothing
  }
  def toJson: JsValue = Json.toJson(underlying)

  override def toString: String = s"Schema($toJson)"

  def title(value: String): This[T] = mapUnderlying(_.copy(title = Some(value)))
  def description(value: String): This[T] = mapUnderlying(_.copy(description = Some(value)))
  def format(value: String): This[T] = mapUnderlying(_.copy(format = Some(value)))
  def default(value: T)(using writes: Writes[T]): This[T] = encodedDefault(writes.writes(value))
  def encodedDefault(value: Any): This[T] = mapUnderlying(_.copy(default = Some(ExampleSingleValue(value))))
  def example(value: T)(using writes: Writes[T]): This[T] = encodedExample(writes.writes(value))
  def encodedExample(value: Any): This[T] = mapUnderlying { u =>
    val ex = ExampleSingleValue(value)
    u.copy(examples = Some(u.examples.fold(List(ex))(_.appended(ex))))
  }
  def deprecated: This[T] = mapUnderlying(_.copy(deprecated = Some(true)))
  def readOnly: This[T] = mapUnderlying(_.copy(readOnly = Some(true)))
  def writeOnly: This[T] = mapUnderlying(_.copy(writeOnly = Some(true)))
  def nullable: This[T] = mapUnderlying(_.nullable)
}

object Schema {

  inline def of[T](using schema: Schema[T]): schema.type = schema

  sealed trait EnumOps[T] { this: Schema[T] =>
    def enumValues(values: List[T])(using writes: Writes[T]): This[T] =
      mapUnderlying(_.copy(
        const = None,
        `enum` = Some(values.map(value => ExampleSingleValue(writes.writes(value)))),
      ))
    def constValue(value: T)(using writes: Writes[T]): This[T] =
      mapUnderlying(_.copy(
        const = Some(ExampleSingleValue(writes.writes(value))),
        `enum` = None,
      ))
  }

  case class IntegerSchema[T] private (protected val underlying: ASchema) extends Schema[T] with EnumOps[T] {
    protected type This[U] = IntegerSchema[U]
    protected def mapUnderlying(f: ASchema => ASchema): This[T] = IntegerSchema[T](f(underlying))
    def as[U]: This[U] = asInstanceOf

    def minimum(value: T)(using IntegerSchema.ToBigInt[T]): This[T] = mapUnderlying(_.copy(minimum = Some(value.toBigDec), exclusiveMinimum = None))
    def maximum(value: T)(using IntegerSchema.ToBigInt[T]): This[T] = mapUnderlying(_.copy(maximum = Some(value.toBigDec), exclusiveMaximum = None))
    def exclusiveMinimum(value: T)(using IntegerSchema.ToBigInt[T]): This[T] = mapUnderlying(_.copy(minimum = None, exclusiveMinimum = Some(value.toBigDec)))
    def exclusiveMaximum(value: T)(using IntegerSchema.ToBigInt[T]): This[T] = mapUnderlying(_.copy(maximum = None, exclusiveMaximum = Some(value.toBigDec)))
  }
  object IntegerSchema {
    def apply[T]: IntegerSchema[T] = new IntegerSchema[T](ASchema(SchemaType.Integer))

    trait ToBigInt[T] {
      def convert(value: T): BigInt

      extension (x: T) {
        def toBigInt: BigInt = convert(x)
        def toBigDec: BigDecimal = BigDecimal(x.toBigInt)
      }
    }
    given ToBigInt[Byte] = BigInt(_)
    given ToBigInt[Short] = BigInt(_)
    given ToBigInt[Int] = BigInt(_)
    given ToBigInt[Long] = BigInt(_)
    given ToBigInt[JBigInt] = BigInt(_)
    given ToBigInt[BigInt] = identity(_)
  }

  case class NumberSchema[T] private (protected val underlying: ASchema) extends Schema[T] with EnumOps[T] {
    protected type This[U] = NumberSchema[U]
    protected def mapUnderlying(f: ASchema => ASchema): This[T] = NumberSchema[T](f(underlying))
    def as[U]: This[U] = asInstanceOf

    def minimum(value: T)(using NumberSchema.ToBigDec[T]): This[T] = mapUnderlying(_.copy(minimum = Some(value.toBigDec), exclusiveMinimum = None))
    def maximum(value: T)(using NumberSchema.ToBigDec[T]): This[T] = mapUnderlying(_.copy(maximum = Some(value.toBigDec), exclusiveMaximum = None))
    def exclusiveMinimum(value: T)(using NumberSchema.ToBigDec[T]): This[T] = mapUnderlying(_.copy(minimum = None, exclusiveMinimum = Some(value.toBigDec)))
    def exclusiveMaximum(value: T)(using NumberSchema.ToBigDec[T]): This[T] = mapUnderlying(_.copy(maximum = None, exclusiveMaximum = Some(value.toBigDec)))
  }
  object NumberSchema {
    def apply[T]: NumberSchema[T] = NumberSchema(ASchema(SchemaType.Number))

    trait ToBigDec[T] {
      def convert(value: T): BigDecimal

      extension (x: T) {
        def toBigDec: BigDecimal = convert(x)
      }
    }
    given ToBigDec[Float] = BigDecimal(_)
    given ToBigDec[Double] = BigDecimal(_)
    given ToBigDec[JBigDecimal] = BigDecimal(_)
    given ToBigDec[BigDecimal] = identity(_)
  }

  case class BooleanSchema[T] private (protected val underlying: ASchema) extends Schema[T] with EnumOps[T] {
    protected type This[U] = BooleanSchema[U]
    protected def mapUnderlying(f: ASchema => ASchema): This[T] = BooleanSchema[T](f(underlying))
    def as[U]: This[U] = asInstanceOf
  }
  object BooleanSchema {
    def apply[T]: BooleanSchema[T] = BooleanSchema(ASchema(SchemaType.Boolean))
  }

  case class StringSchema[T] private (protected val underlying: ASchema) extends Schema[T] with EnumOps[T] {
    protected type This[U] = StringSchema[U]
    protected def mapUnderlying(f: ASchema => ASchema): This[T] = StringSchema[T](f(underlying))
    def as[U]: This[U] = asInstanceOf

    def minLength(value: Int): This[T] = mapUnderlying(_.copy(minLength = Some(value)))
    def maxLength(value: Int): This[T] = mapUnderlying(_.copy(maxLength = Some(value)))
    def pattern(value: String): This[T] = mapUnderlying(_.copy(pattern = Some(Pattern(value))))
  }
  object StringSchema {
    def apply[T]: StringSchema[T] = StringSchema(ASchema(SchemaType.String))
  }

  case class ArraySchema[T] private (protected val underlying: ASchema) extends Schema[T] with EnumOps[T] {
    protected type This[U] = ArraySchema[U]
    protected def mapUnderlying(f: ASchema => ASchema): This[T] = ArraySchema[T](f(underlying))
    def as[U]: This[U] = asInstanceOf

    def items(value: Schema[?]): This[T] = mapUnderlying(_.copy(items = Some(value.underlying)))
    def prefixItems(value: List[Schema[?]]): This[T] = mapUnderlying(_.copy(prefixItems = Some(value.map(_.underlying))))
    def minItems(value: Int): This[T] = mapUnderlying(_.copy(minItems = Some(value)))
    def maxItems(value: Int): This[T] = mapUnderlying(_.copy(maxItems = Some(value)))
    def uniqueItems: This[T] = mapUnderlying(_.copy(uniqueItems = Some(true)))
  }
  object ArraySchema {
    def apply[T]: ArraySchema[T] = ArraySchema(ASchema(SchemaType.Array))
  }

  case class ObjectSchema[T] private (protected val underlying: ASchema) extends Schema[T] with EnumOps[T] {
    protected type This[U] = ObjectSchema[U]
    protected def mapUnderlying(f: ASchema => ASchema): This[T] = ObjectSchema[T](f(underlying))
    def as[U]: This[U] = asInstanceOf

    def property(name: String, schema: Schema[?], required: Boolean): This[T] =
      mapUnderlying(u => u.copy(
        properties = u.properties.updated(name, schema.underlying),
        required = u.required ++ Option.when(required)(name),
      ))
    def additionalProperties(value: Schema[?]): This[T] = mapUnderlying(_.copy(additionalProperties = Some(value.underlying)))
    def additionalProperties(value: Boolean): This[T] = additionalProperties(if (value) AnySchema else NothingSchema)
    def unevaluatedProperties(value: Schema[?]): This[T] = mapUnderlying(_.copy(unevaluatedProperties = Some(value.underlying)))
    def unevaluatedProperties(value: Boolean): This[T] = unevaluatedProperties(if (value) AnySchema else NothingSchema)
    def minProperties(value: Int): This[T] = mapUnderlying(_.copy(minProperties = Some(value)))
    def maxProperties(value: Int): This[T] = mapUnderlying(_.copy(maxProperties = Some(value)))
  }
  object ObjectSchema {
    def apply[T]: ObjectSchema[T] = ObjectSchema(ASchema(SchemaType.Object))
  }

  case class NullSchema[T] private (protected val underlying: ASchema) extends Schema[T] {
    protected type This[U] = NullSchema[U]
    protected def mapUnderlying(f: ASchema => ASchema): This[T] = NullSchema[T](f(underlying))
    def as[U]: This[U] = asInstanceOf
    override def nullable: This[T] = this // null | null == null
  }
  object NullSchema {
    def apply[T]: NullSchema[T] = NullSchema(ASchema.Null)
  }

  case class AnySchema[T] private (protected val underlying: ASchema) extends Schema[T] {
    protected type This[U] = AnySchema[U]
    protected def mapUnderlying(f: ASchema => ASchema): This[T] = AnySchema[T](f(underlying))
    def as[U]: This[U] = asInstanceOf
    override def nullable: This[T] = this // any | null == any
  }
  case object AnySchema extends Schema[Any] {
    protected type This[U] = AnySchema[U]
    protected def underlying: SchemaLike = AAnySchema.Anything
    protected def mapUnderlying(f: ASchema => ASchema): This[Any] = AnySchema[Any](f(ASchema.Empty))
    def as[U]: This[U] = AnySchema(ASchema.Empty)
    def apply[T]: AnySchema[T] = AnySchema(ASchema.Empty)
  }

  case class NothingSchema[T] private (protected val underlying: ASchema) extends Schema[T] {
    protected type This[U] = NothingSchema[U]
    protected def mapUnderlying(f: ASchema => ASchema): This[T] = NothingSchema[T](f(underlying))
    def as[U]: This[U] = asInstanceOf
  }
  case object NothingSchema extends Schema[Nothing] {
    protected type This[U] = NothingSchema[U]
    protected def underlying: SchemaLike = AAnySchema.Nothing
    protected def mapUnderlying(f: ASchema => ASchema): This[Nothing] = NothingSchema[Nothing](f(ASchema.Nothing))
    def as[U]: This[U] = NothingSchema(ASchema.Nothing)
    def apply[T](): NothingSchema[T] = NothingSchema(ASchema.Nothing)
  }

  given IntegerSchema[Byte] = IntegerSchema[Byte].format(SchemaFormat.Int32).minimum(Byte.MinValue).maximum(Byte.MaxValue)
  given IntegerSchema[Short] = IntegerSchema[Short].format(SchemaFormat.Int32).minimum(Short.MinValue).maximum(Short.MaxValue)
  given IntegerSchema[Int] = IntegerSchema[Int].format(SchemaFormat.Int32)
  given IntegerSchema[Long] = IntegerSchema[Long].format(SchemaFormat.Int64)
  given IntegerSchema[BigInt] = IntegerSchema[BigInt]
  given IntegerSchema[JBigInt] = IntegerSchema[JBigInt]
  given NumberSchema[Float] = NumberSchema[Float].format(SchemaFormat.Float)
  given NumberSchema[Double] = NumberSchema[Double].format(SchemaFormat.Double)
  given NumberSchema[BigDecimal] = NumberSchema[BigDecimal]
  given NumberSchema[JBigDecimal] = NumberSchema[JBigDecimal]
  given BooleanSchema[Boolean] = BooleanSchema[Boolean]
  given StringSchema[String] = StringSchema[String]
  given StringSchema[UUID] = StringSchema[UUID].format("uuid")
  given StringSchema[URI] = StringSchema[URI].format("uri")
  given ObjectSchema[JsObject] = ObjectSchema[JsObject]
  given ArraySchema[JsArray] = ArraySchema[JsArray]
  given AnySchema[JsValue] = AnySchema[JsValue]
  given StringSchema[JsString] = StringSchema[JsString]
  given NumberSchema[JsNumber] = NumberSchema[JsNumber]
  given BooleanSchema[JsBoolean] = BooleanSchema[JsBoolean]
  given NullSchema[JsNull.type] = NullSchema[JsNull.type]
  given AnySchema[JsonNode] = AnySchema[JsonNode]
  given ObjectSchema[ObjectNode] = ObjectSchema[ObjectNode]
  given ArraySchema[ArrayNode] = ArraySchema[ArrayNode]
  given StringSchema[java.util.Date] = StringSchema[java.util.Date].format(SchemaFormat.Date)
  given StringSchema[LocalDate] = StringSchema[LocalDate].format(SchemaFormat.Date)
  given StringSchema[LocalDateTime] = StringSchema[LocalDateTime].format(SchemaFormat.DateTime)
  given StringSchema[OffsetDateTime] = StringSchema[OffsetDateTime].format(SchemaFormat.DateTime)
  given StringSchema[ZonedDateTime] = StringSchema[ZonedDateTime].format(SchemaFormat.DateTime)
  given StringSchema[Instant] = StringSchema[Instant].format(SchemaFormat.DateTime)
  given StringSchema[LocalTime] = StringSchema[LocalTime].format("time")
  given StringSchema[ZoneId] = StringSchema[ZoneId]
  given StringSchema[Locale] = StringSchema[Locale]
  given StringSchema[Duration] = StringSchema[Duration].format("duration")
  given StringSchema[Period] = StringSchema[Period].format("duration")
  given [K: KeyReads: KeyWrites, V: Schema]: ObjectSchema[Map[K, V]] = ObjectSchema[Map[K, V]].additionalProperties(Schema.of[V])
  given [V: Schema]: ObjectSchema[Map[String, V]] = ObjectSchema[Map[String, V]].additionalProperties(Schema.of[V])
  given [T: Schema]: ArraySchema[Array[T]] = ArraySchema[Array[T]].items(Schema.of[T])
  given [T: Schema, C[X] <: Iterable[X]]: ArraySchema[C[T]] = ArraySchema[C[T]].items(Schema.of[T])
  given [T: Schema, S[X] <: Set[X]]: ArraySchema[S[T]] = ArraySchema[S[T]].items(Schema.of[T]).uniqueItems

  inline given [T <: Tuple]: ArraySchema[T] = {
    import scala.compiletime.*
    ArraySchema[T]
      .minItems(constValue[Tuple.Size[T]])
      .maxItems(constValue[Tuple.Size[T]])
      .prefixItems(tuplePrefixItems[T])
  }

  private inline def tuplePrefixItems[T <: Tuple]: List[Schema[?]] = {
    import scala.compiletime.*
    inline erasedValue[T] match {
      case _: EmptyTuple => Nil
      case _: (h *: t) => summonInline[Schema[h]] :: tuplePrefixItems[t]
    }
  }

  def enumSchema[E <: Enumeration](`enum`: E): StringSchema[`enum`.Value] = {
    given Writes[`enum`.Value] = Writes.of[String].contramap(_.toString)
    StringSchema[`enum`.Value].enumValues(`enum`.values.toList)
  }

  inline def derived[T]: ObjectSchema[T] = ${ internal.SchemaMacros.derivedMacro[T] }

  /**
   * Annotations applied during schema derivation using [[derived]]
   */
  object annotations {
    class title(val value: String) extends StaticAnnotation with Serializable
    class description(val value: String) extends StaticAnnotation with Serializable
    class example(val value: Any) extends StaticAnnotation with Serializable
    class encodedExample(val value: Any) extends StaticAnnotation with Serializable
    class default(val value: Any) extends StaticAnnotation with Serializable
    class encodedDefault(val value: Any) extends StaticAnnotation with Serializable
    class format(val value: String) extends StaticAnnotation with Serializable
    class deprecated extends StaticAnnotation with Serializable
    class readOnly extends StaticAnnotation with Serializable
    class writeOnly extends StaticAnnotation with Serializable
    class hidden extends StaticAnnotation with Serializable
  }
}
