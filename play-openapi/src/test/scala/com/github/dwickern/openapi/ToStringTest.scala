package com.github.dwickern.openapi

import org.scalactic.Prettifier
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers.*

class ToStringTest extends AnyFunSuite {

  test("path param") {
    val param = Param.path[String]("id")
    val expected = """Param({"name":"id","in":"path","required":true,"schema":{"type":"string"}})"""
    val actual = param.toString
    actual should === (expected)
    Prettifier.default(param) should === (expected)
  }

  test("query param") {
    val param = Param.query[String]("filter")
    val expected = """Param({"name":"filter","in":"query","schema":{"type":"string"}})"""
    val actual = param.toString
    actual should === (expected)
    Prettifier.default(param) should === (expected)
  }

  test("unknown param") {
    val param = Param.unknown[String]
    val expected = """Param({"name":null,"in":"unknown","schema":{"type":"string"}})"""
    val actual = param.toString
    actual should === (expected)
    Prettifier.default(param) should === (expected)
  }

  test("header") {
    val header = Header[BigDecimal]("x-number")
    val expected = """Header({"x-number":{"schema":{"type":"number"}}})"""
    val actual = header.toString
    actual should === (expected)
    Prettifier.default(header) should === (expected)
  }

  test("media") {
    val header = Media.json[String]
    val expected = """Media({"application/json":{"schema":{"type":"string"}}})"""
    val actual = header.toString
    actual should === (expected)
    Prettifier.default(header) should === (expected)
  }

  test("request body") {
    val body = RequestBody(Media.json[String]).description("test")
    val expected = """RequestBody({"description":"test","content":{"application/json":{"schema":{"type":"string"}}}})"""
    val actual = body.toString
    actual should === (expected)
    Prettifier.default(body) should === (expected)
  }

  test("response") {
    val response = Response(200, "success")
    val expected = """Response({"200":{"description":"success"}})"""
    val actual = response.toString
    actual should === (expected)
    Prettifier.default(response) should === (expected)
  }

  test("default response") {
    val response = Response.default("error")
    val expected = """Response({"default":{"description":"error"}})"""
    val actual = response.toString
    actual should === (expected)
    Prettifier.default(response) should === (expected)
  }

  test("operation") {
    val operation = Operation("search")
      .verb(HttpVerb.POST)
      .path("/search")
      .response(Response(200, "success"))
    val expected = """Operation({"verb":"POST","path":"/search","operationId":"search","responses":{"200":{"description":"success"}}})"""
    val actual = operation.toString
    actual should === (expected)
    Prettifier.default(operation) should === (expected)
  }

  test("hidden operation") {
    val operation = Operation.hidden
    val expected = """Operation({"hidden":true,"responses":{"default":{"description":""}}})"""
    val actual = operation.toString
    actual should === (expected)
    Prettifier.default(operation) should === (expected)
  }

  test("operation with unknown param") {
    val operation = Operation.empty.param(Param.unknown[String])
    val expected = """Operation({"parameters":[{"name":null,"in":"unknown","schema":{"type":"string"}}],"responses":{"default":{"description":""}}})"""
    val actual = operation.toString
    actual should === (expected)
    Prettifier.default(operation) should === (expected)
  }

  test("openapi") {
    val openApi = OpenApi("title", "1.0")
      .operation(
        Operation.empty
          .verb(HttpVerb.POST)
          .path("/search")
          .response(Response(200, "success"))
      )
    openApi.toString should startWith ("OpenApi(")
    Prettifier.default(openApi) should === (openApi.toString)
  }
}
