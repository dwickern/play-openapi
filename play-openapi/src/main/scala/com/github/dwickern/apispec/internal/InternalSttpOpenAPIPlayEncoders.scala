package com.github.dwickern.apispec.internal

import play.api.libs.json.*
import sttp.apispec.openapi.*
import sttp.apispec.*

import scala.collection.immutable.ListMap

/**
 * Based on Circe encoders
 * @see https://github.com/softwaremill/sttp-apispec/blob/v0.11.10/openapi-circe/src/main/scala/sttp/apispec/openapi/internal/InternalSttpOpenAPICirceEncoders.scala
 */
trait InternalSttpOpenAPIPlayEncoders extends JsonSchemaPlayEncoders {
  given OWrites[Reference] = Json.writes[Reference].dropNulls
  given [T : Writes]: Writes[ReferenceOr[T]] = {
    case Left(ref) => Json.toJson(ref)
    case Right(item) => Json.toJson(item)
  }
  given OWrites[OAuthFlow] = {
    // all OAuth flow object MUST include a scopes field, but it MAY be empty.
    given Writes[ListMap[String, String]] = doWriteListMap(nullWhenEmpty = false)
    Json.writes[OAuthFlow].dropNullsExpandExtensions
  }
  given OWrites[OAuthFlows] = Json.writes[OAuthFlows].dropNullsExpandExtensions
  given OWrites[SecurityScheme] = Json.writes[SecurityScheme].dropNullsExpandExtensions
  given OWrites[Header] = Json.writes[Header].dropNulls
  given OWrites[Example] = Json.writes[Example].dropNullsExpandExtensions
  given OWrites[Response] = Json.writes[Response].dropNullsExpandExtensions
  given OWrites[Link] = Json.writes[Link].dropNullsExpandExtensions
  given OWrites[Encoding] = Json.writes[Encoding].dropNullsExpandExtensions
  given OWrites[MediaType] = Json.writes[MediaType].dropNullsExpandExtensions
  given OWrites[RequestBody] = Json.writes[RequestBody].dropNullsExpandExtensions
  given Writes[ParameterStyle] = Writes.of[String].contramap(_.value)
  given Writes[ParameterIn] = Writes.of[String].contramap {
    case null =>
      // special case for UnknownParam.toString
      "unknown"
    case p => p.value
  }
  given OWrites[Parameter] = Json.writes[Parameter].dropNullsExpandExtensions
  given OWrites[ListMap[ResponsesKey, ReferenceOr[Response]]] = { responses =>
    val fields = responses.map {
      case (ResponsesDefaultKey, r) => "default" -> Json.toJson(r)
      case (ResponsesCodeKey(code), r) => code.toString -> Json.toJson(r)
      case (ResponsesRangeKey(range), r) => s"${range}XX" -> Json.toJson(r)
    }
    JsObject(fields)
  }
  given OWrites[Responses] = { case Responses(responses, extensions) =>
    Json.toJsObject(extensions).deepMerge(Json.toJsObject(responses))
  }
  given OWrites[Operation] = {
    // An empty security requirement should be represented as an empty object (`{}`), not `null`
    given Writes[SecurityRequirement] = doWriteListMap(nullWhenEmpty = false)
    Json.writes[Operation].dropNullsExpandExtensions
  }
  given OWrites[PathItem] = Json.writes[PathItem].dropNullsExpandExtensions
  given OWrites[Callback] = OWrites.of[ListMap[String, ReferenceOr[PathItem]]].contramap[Callback](_.pathItems)
  given Writes[Paths] = { case Paths(pathItems, extensions) =>
    Json.toJsObject(pathItems).deepMerge(Json.toJsObject(extensions))
  }
  given OWrites[Components] = Json.writes[Components].dropNullsExpandExtensions
  given OWrites[ServerVariable] = Json.writes[ServerVariable].dropNullsExpandExtensions
  given OWrites[Server] = Json.writes[Server].dropNullsExpandExtensions
  given OWrites[Tag] = Json.writes[Tag].dropNullsExpandExtensions
  given OWrites[Info] = Json.writes[Info].dropNullsExpandExtensions
  given OWrites[Contact] = Json.writes[Contact].dropNullsExpandExtensions
  given OWrites[License] = Json.writes[License].dropNullsExpandExtensions
  given OWrites[OpenAPI] = Json.writes[OpenAPI].dropNullsExpandExtensions
}
