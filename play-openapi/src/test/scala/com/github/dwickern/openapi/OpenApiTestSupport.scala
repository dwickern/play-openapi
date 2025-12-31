package com.github.dwickern.openapi

import io.swagger.v3.parser.OpenAPIV3Parser
import org.scalatest.matchers.{MatchResult, Matcher}
import play.api.libs.json.Json

import scala.jdk.CollectionConverters.given

object OpenApiTestSupport {

  val beValidOpenAPI: Matcher[OpenApi] = spec => {
    val result = new OpenAPIV3Parser().readContents(Json.stringify(spec.toJson))
    val errors = result.getMessages.asScala
    MatchResult(
      matches = errors.isEmpty,
      rawFailureMessage = "OpenAPI spec {0} is not valid: {2}",
      failureMessageArgs = Vector(spec, errors.headOption.orNull),
      rawNegatedFailureMessage = "OpenAPI spec {0} is valid",
      negatedFailureMessageArgs = Vector(spec),
    )
  }
}
