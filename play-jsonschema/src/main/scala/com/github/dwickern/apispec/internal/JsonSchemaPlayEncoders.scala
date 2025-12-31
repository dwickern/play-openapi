package com.github.dwickern.apispec.internal

import play.api.libs.json.*
import sttp.apispec.*

import scala.collection.immutable.ListMap
import scala.util.Try

/**
 * Based on Circe encoders
 * @see https://github.com/softwaremill/sttp-apispec/blob/v0.11.10/jsonschema-circe/src/main/scala/sttp/apispec/internal/JsonSchemaCirceEncoders.scala
 */
trait JsonSchemaPlayEncoders {
  def anyObjectEncoding: AnySchema.Encoding
  def openApi30: Boolean = false

  given Writes[ExtensionValue] = { e =>
    Try(Json.parse(e.value)).getOrElse(Json.toJson(e.value))
  }
  given Writes[ExampleSingleValue] = {
    case ExampleSingleValue(value: JsValue)    => value
    case ExampleSingleValue(value: String)     => Try(Json.parse(value)).getOrElse(Json.toJson(value))
    case ExampleSingleValue(value: Int)        => Json.toJson(value)
    case ExampleSingleValue(value: Short)      => Json.toJson(value)
    case ExampleSingleValue(value: Long)       => Json.toJson(value)
    case ExampleSingleValue(value: Float)      => Json.toJson(value)
    case ExampleSingleValue(value: Double)     => Json.toJson(value)
    case ExampleSingleValue(value: Boolean)    => Json.toJson(value)
    case ExampleSingleValue(value: BigDecimal) => Json.toJson(value)
    case ExampleSingleValue(value: BigInt)     => Json.toJson(value)
    case ExampleSingleValue(null)              => JsNull
    case ExampleSingleValue(value)             => Json.toJson(value.toString)
  }
  given Writes[ExampleMultipleValue] = { e =>
    // TODO: was it intended to encode `ExampleMultipleValue(Nil)` to `[]` rather than `null`?
    JsArray(e.values.map(v => Json.toJson(ExampleSingleValue(v))))
  }
  given Writes[ExampleValue] = {
    case e: ExampleMultipleValue => Json.toJson(e)
    case e: ExampleSingleValue => Json.toJson(e)
  }
  given Writes[SchemaType] = Writes.of[String].contramap(_.value)
  given KeyWrites[Pattern] = _.value
  given Writes[Pattern] = Writes.of[String].contramap(_.value)
  given OWrites[Discriminator] = Json.writes[Discriminator].dropNulls
  given OWrites[ExternalDocumentation] = Json.writes[ExternalDocumentation].dropNullsExpandExtensions
  given Writes[AnySchema] = {
    case AnySchema.Anything =>
      anyObjectEncoding match {
        case AnySchema.Encoding.Object => JsObject.empty
        case AnySchema.Encoding.Boolean => JsTrue
      }
    case AnySchema.Nothing =>
      anyObjectEncoding match {
        case AnySchema.Encoding.Object => Json.obj("not" -> JsObject.empty)
        case AnySchema.Encoding.Boolean => JsFalse
      }
  }
  given [T: Writes]: Writes[List[T]] = {
    case Nil => JsNull
    case list => Writes.iterableWrites2[T, List[T]].writes(list)
  }
  given [V: Writes]: Writes[ListMap[String, V]] = doWriteListMap(nullWhenEmpty = true)
  given [K: KeyWrites, V: Writes]: Writes[ListMap[K, V]] = doWriteKeyedListMap(nullWhenEmpty = true)

  given Writes[SchemaLike] = {
    case s: AnySchema => Json.toJson(s)
    case s: Schema => Json.toJson(s)(using schemaWrites) // break mutual recursion cycle
  }

  given schemaWrites: OWrites[Schema] = OWrites { (s: Schema) =>
    // In OpenAPI 3.0 the keyword "const" is not allowed and needs to be replaced by an "enum" with one element
    val enumAndConstFields =
      if (openApi30 && s.const.isDefined)
        Json.obj("enum" -> s.const.map(List(_)), "const" -> JsNull)
      else
        Json.obj("enum" -> s.`enum`, "const" -> s.const)

    // Nullable $ref Schema is represented as {"anyOf": [{"$ref": "some-ref"}, {"type": "null"}]}
    // In OpenAPI 3.0, we need to translate it to {"allOf": [{"$ref": "some-ref"}], "nullable": true}
    val wrappedNullableRef30 = s.anyOf match {
      case List(refSchema: Schema, Schema.Null) if refSchema.$ref.isDefined && openApi30 =>
        Some(refSchema)
      case _ => None
    }

    val typeAndNullable = s.`type` match {
      case Some(List(tpe)) =>
        Json.obj("type" -> tpe)
      case Some(List(tpe, SchemaType.Null)) if openApi30 =>
        Json.obj("type" -> tpe, "nullable" -> true)
      case None if wrappedNullableRef30.isDefined =>
        Json.obj("nullable" -> true)
      case t =>
        Json.obj("type" -> t)
    }

    val minFields = (s.minimum, s.exclusiveMinimum) match {
      case (None, Some(min)) if openApi30 =>
        Json.obj("minimum" -> min, "exclusiveMinimum" -> true)
      case _ =>
        Json.obj("minimum" -> s.minimum, "exclusiveMinimum" -> s.exclusiveMinimum)
    }

    val maxFields = (s.maximum, s.exclusiveMaximum) match {
      case (None, Some(max)) if openApi30 =>
        Json.obj("maximum" -> max, "exclusiveMaximum" -> true)
      case _ =>
        Json.obj("maximum" -> s.maximum, "exclusiveMaximum" -> s.exclusiveMaximum)
    }

    val exampleFields = s.examples match {
      case Some(List(example)) if openApi30 =>
        Json.obj("example" -> example)
      case _ =>
        Json.obj("examples" -> s.examples)
    }

    Json.obj(
      "$schema" -> s.$schema,
      "$vocabulary" -> s.$vocabulary,
      "$id" -> s.$id,
      "$anchor" -> s.$anchor,
      "$dynamicAnchor" -> s.$dynamicAnchor,
      "$ref" -> s.$ref,
      "$dynamicRef" -> s.$dynamicRef,
      "$comment" -> s.$comment,
      "$defs" -> s.$defs,
      "title" -> s.title,
      "description" -> s.description,
      "default" -> s.default,
      "deprecated" -> s.deprecated,
      "readOnly" -> s.readOnly,
      "writeOnly" -> s.writeOnly
    ) ++ exampleFields ++ typeAndNullable ++ enumAndConstFields ++ Json.obj(
      "format" -> s.format,
      "allOf" -> wrappedNullableRef30.map(List(_)).getOrElse(s.allOf),
      "anyOf" -> (if (wrappedNullableRef30.isDefined) List.empty[SchemaLike] else s.anyOf),
      "oneOf" -> s.oneOf,
      "not" -> s.not,
      "if" -> s.`if`,
      "then" -> s.`then`,
      "else" -> s.`else`,
      "dependentSchemas" -> s.dependentSchemas,
      "multipleOf" -> s.multipleOf
    ) ++ minFields ++ maxFields ++ Json.obj(
      "maxLength" -> s.maxLength,
      "minLength" -> s.minLength,
      "pattern" -> s.pattern,
      "maxItems" -> s.maxItems,
      "minItems" -> s.minItems,
      "uniqueItems" -> s.uniqueItems,
      "maxContains" -> s.maxContains,
      "minContains" -> s.minContains,
      "prefixItems" -> s.prefixItems,
      "items" -> s.items,
      "contains" -> s.contains,
      "unevaluatedItems" -> s.unevaluatedItems,
      "maxProperties" -> s.maxProperties,
      "minProperties" -> s.minProperties,
      "required" -> s.required,
      "dependentRequired" -> s.dependentRequired,
      "discriminator" -> s.discriminator,
      "properties" -> s.properties,
      "patternProperties" -> s.patternProperties,
      "additionalProperties" -> s.additionalProperties,
      "propertyNames" -> s.propertyNames,
      "unevaluatedProperties" -> s.unevaluatedProperties,
      "externalDocs" -> s.externalDocs,
      "extensions" -> s.extensions
    )
  }.dropNullsExpandExtensions

  private[apispec] def doWriteListMap[V: Writes](nullWhenEmpty: Boolean): Writes[ListMap[String, V]] =
    maybeNullWhenEmpty(Writes.genericMapWrites[V, ListMap], nullWhenEmpty)
  private[apispec] def doWriteKeyedListMap[K: KeyWrites, V: Writes](nullWhenEmpty: Boolean): Writes[ListMap[K, V]] =
    maybeNullWhenEmpty(Writes.keyMapWrites[K, V, ListMap], nullWhenEmpty)

  private def maybeNullWhenEmpty[K, V](writes: OWrites[ListMap[K, V]], nullWhenEmpty: Boolean): Writes[ListMap[K, V]] = {
    if (nullWhenEmpty)
      Writes { map => if (map.isEmpty) JsNull else writes.writes(map) }
    else
      writes
  }
}

extension [T](w: OWrites[T]) {
  private[apispec] def dropNulls: OWrites[T] =
    w.transform((obj: JsObject) => JsObject(obj.value.filterNot(_._2 == JsNull)))
}

extension [T <: {def extensions: ListMap[String, ExtensionValue]}](w: OWrites[T]) {
  private[apispec] def dropNullsExpandExtensions: OWrites[T] =
    w.dropNulls.transform(expandExtensions)
}

private def expandExtensions(jsonObject: JsObject): JsObject = {
  val jsonWithoutExt = jsonObject - "extensions"
  val extObject = (jsonObject \ "extensions").asOpt[JsObject].getOrElse(JsObject.empty)
  extObject ++ jsonWithoutExt
}
