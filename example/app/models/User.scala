package models

import com.github.dwickern.jsonschema.Schema
import com.github.dwickern.jsonschema.Schema.ObjectSchema
import com.github.dwickern.jsonschema.Schema.annotations.*
import play.api.libs.json.{Json, OFormat}

import java.util.UUID

@title("User")
case class User(
  @description("User ID")
  @readOnly
  id: Option[Int],

  @example("John Smith")
  @example("Jane Doe")
  name: String,

  @default(false)
  disabled: Boolean = false,
)

object User {
  given OFormat[User] = Json.format
  given ObjectSchema[User] = Schema.derived
}
