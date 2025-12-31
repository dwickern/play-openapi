package com.github.dwickern.jsonschema

import com.networknt.schema.dialect.Dialects
import com.networknt.schema.{InputFormat, SchemaLocation, SchemaRegistry}
import org.scalatest.matchers.{MatchResult, Matcher}
import play.api.libs.json.{JsValue, Json, Reads}

import scala.jdk.CollectionConverters.given

object SchemaTestSupport {

  private val dialect = Dialects.getDraft202012
  private val schemaRegistry = SchemaRegistry.withDialect(dialect)

  val beValidJsonSchema: Matcher[Schema[?]] = schema => {
    val metaSchema = schemaRegistry.getSchema(SchemaLocation.of(dialect.getId))
    val errors = metaSchema.validate(Json.stringify(schema.toJson), InputFormat.JSON).asScala
    MatchResult(
      matches = errors.isEmpty,
      rawFailureMessage = "Schema {0} is not valid for dialect {1}: {2}",
      failureMessageArgs = Vector(schema, dialect, errors.headOption.orNull),
      rawNegatedFailureMessage = "Schema {0} is valid for dialect {1}",
      negatedFailureMessageArgs = Vector(schema, dialect),
    )
  }

  def beValidForSchema[T: Schema]: Matcher[JsValue] = {
    val schema = Schema.of[T]
    val compiledSchema = schemaRegistry.getSchema(Json.stringify(schema.toJson), InputFormat.JSON)
    value => {
      val errors = compiledSchema.validate(Json.stringify(value), InputFormat.JSON).asScala
      MatchResult(
        matches = errors.isEmpty,
        rawFailureMessage = "Value {0} is not valid for schema {1}: {2}",
        failureMessageArgs = Vector(value, schema, errors.headOption.orNull),
        rawNegatedFailureMessage = "Value {0} is valid for schema {1}",
        negatedFailureMessageArgs = Vector(value, schema),
      )
    }
  }

  def beValidForCodec[T: Reads]: Matcher[JsValue] = { value =>
    val result = Json.fromJson[T](value)
    MatchResult(
      matches = result.isSuccess,
      rawFailureMessage = "Value {0} did not decode successfully",
      rawNegatedFailureMessage = "Value {0} decoded successfully",
      args = Vector(value),
    )
  }
}
