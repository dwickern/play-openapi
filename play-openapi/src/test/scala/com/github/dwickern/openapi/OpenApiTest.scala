package com.github.dwickern.openapi

import com.github.dwickern.openapi.OpenApiTestSupport.*
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers.*

class OpenApiTest extends AnyFunSuite {

  test("empty") {
    OpenApi.empty should beValidOpenAPI
  }

  test("shorthand") {
    val add = Operation.empty
      .verb(HttpVerb.GET)
      .path("/api/add")
      .param(QueryParam[Int]("x"))
      .param(QueryParam[Int]("y"))
      .response(Response(200, "success").content(Media.json[Int]))

    val openApi = OpenApi("Addition API", "1.0")
      .operation(add)

    openApi should beValidOpenAPI
  }
}
