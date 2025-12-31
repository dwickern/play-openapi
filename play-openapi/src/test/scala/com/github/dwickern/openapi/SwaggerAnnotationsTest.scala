package com.github.dwickern.openapi

import com.github.dwickern.jsonschema.Schema
import com.github.dwickern.jsonschema.Schema.ObjectSchema
import io.swagger.annotations.*
import org.scalactic
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers.*
import play.api.libs.json.Json
import play.api.libs.streams.Accumulator
import play.api.mvc.{BaseController, ControllerComponents, EssentialAction}
import play.api.test.Helpers.stubControllerComponents

import java.net.URI
import javax.inject.Inject

class SwaggerAnnotationsTest extends AnyFunSuite {

  /**
   * A type without a [[com.github.dwickern.jsonschema.Schema]] defined.
   * Used to verify the macro doesn't try to summon a schema for hidden APIs.
   */
  private class NoSchema

  /**
   * @see https://github.com/swagger-api/swagger-core/blob/v1.6.16/modules/swagger-jaxrs/src/main/java/io/swagger/jaxrs/Reader.java#L954-L957
   */
  private val swaggerDefaultResponse = Response(200, "successful operation")

  test("no Api annotation") {
    /**
     * By default, Swagger-Core will only include and introspect only classes that are annotated
     * with @Api and will ignore other resources (JAX-RS endpoints, Servlets and so on).
     */
    class ApiHidden @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      @ApiOperation(value = "add two numbers", response = classOf[NoSchema])
      def action(p: NoSchema) = Action(NoContent)
    }
    val controller = new ApiHidden(stubControllerComponents())
    val operation = Operation.fromAction(controller.action(_))
    operation should === (Operation.hidden)
  }

  test("Api(hidden = true)") {
    @Api(hidden = true)
    class ApiHidden @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      @ApiOperation(value = "add two numbers", response = classOf[NoSchema])
      def action(p: NoSchema) = Action(NoContent)
    }
    val controller = new ApiHidden(stubControllerComponents())
    val operation = Operation.fromAction(controller.action(_))
    operation should === (Operation.hidden)
  }

  test("ApiOperation(hidden = true)") {
    @Api
    class ApiHidden @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      @ApiOperation(value = "", hidden = true, response = classOf[NoSchema])
      def action(p: NoSchema) = Action(NoContent)
    }
    val controller = new ApiHidden(stubControllerComponents())

    val operation = Operation.fromAction(controller.action)
    operation should === (Operation.hidden)
  }

  test("ApiParam(hidden = true)") {
    @Api
    class MyController @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      def action(@ApiParam(hidden = true) p: NoSchema) = Action(NoContent)
    }
    val controller = new MyController(stubControllerComponents())

    val operation = Operation.fromAction(controller.action)
    operation should === (Operation("action").response(swaggerDefaultResponse))
  }

  test("Api annotation only") {
    @Api
    class MyController @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      val actionVal = Action(NoContent)
      def actionDef = Action(NoContent)
      def actionWithParens() = Action(NoContent)
      def actionWithParam(x: Int) = Action(NoContent)
      def actionWithParams(x: Int, y: String) = Action(NoContent)
      def essentialAction = EssentialAction(rh => Accumulator.done(NoContent))
    }
    val controller = new MyController(stubControllerComponents())
    Operation.fromAction(controller.actionVal) should === (Operation("actionVal").response(swaggerDefaultResponse))
    Operation.fromAction(() => controller.actionVal) should === (Operation("actionVal").response(swaggerDefaultResponse))
    Operation.fromAction(controller.actionDef) should === (Operation("actionDef").response(swaggerDefaultResponse))
    Operation.fromAction(() => controller.actionDef) should === (Operation("actionDef").response(swaggerDefaultResponse))
    Operation.fromAction(controller.actionWithParens()) should === (Operation("actionWithParens").response(swaggerDefaultResponse))
    Operation.fromAction(() => controller.actionWithParens()) should === (Operation("actionWithParens").response(swaggerDefaultResponse))
    Operation.fromAction(controller.actionWithParam(_: Int)) should === (Operation("actionWithParam").param[Int].response(swaggerDefaultResponse))
    Operation.fromAction(controller.actionWithParams(_: Int, _: String)) should === (Operation("actionWithParams").param[Int].param[String].response(swaggerDefaultResponse))
    Operation.fromAction(controller.essentialAction) should === (Operation("essentialAction").response(swaggerDefaultResponse))
  }

  test("ApiOperation") {
    @Api
    class MyController @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      @ApiOperation(
        value = "response",
        nickname = "nickname",
        notes = "notes",
        tags = Array("tag1", "tag2"),
        response = classOf[Int],
        httpMethod = "GET",
        hidden = false,
      )
      def action = Action(Ok(Json.toJson(1)))
    }
    val controller = new MyController(stubControllerComponents())

    val actual = Operation.fromAction(controller.action)
    val expected = Operation("nickname")
      .summary("response")
      .description("notes")
      .tags("tag1", "tag2")
      .response(swaggerDefaultResponse.content(Media.json[Int]))
      .verb(HttpVerb.GET)

    actual should === (expected)
  }

  test("ApiOperation with response container") {
    @Api
    class MyController @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      @ApiOperation(value = "list response", response = classOf[Int], responseContainer = "List")
      def action = Action(Ok(Json.toJson(List(1))))
    }
    val controller = new MyController(stubControllerComponents())

    val actual = Operation.fromAction(controller.action)
    val expected = Operation("action")
      .summary("list response")
      .response(swaggerDefaultResponse.content(Media.json[List[Int]]))
    actual should === (expected)
  }

  test("ApiOperation with default response") {
    @Api
    class MyController @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      @ApiOperation(value = "default response", response = classOf[Int], code = 0)
      def action = Action(Ok(Json.toJson(1)))
    }
    val controller = new MyController(stubControllerComponents())

    val actual = Operation.fromAction(controller.action)
    val expected = Operation("action")
      .summary("default response")
      .response(Response.default("successful operation").content(Media.json[Int]))
    actual should === (expected)
  }

  test("ApiOperation with response headers") {
    @Api
    class MyController @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      @ApiOperation(
        value = "response headers",
        response = classOf[String],
        responseHeaders = Array(
          new ResponseHeader(name = "x-string", response = classOf[String], description = "description"),
          new ResponseHeader(name = "x-int", response = classOf[Int]),
          new ResponseHeader(name = "x-set-of-string", response = classOf[String], responseContainer = "Set"),
          new ResponseHeader(name = "x-ignored"),
          new ResponseHeader(response = classOf[NoSchema]),
        )
      )
      def action = Action(NoContent)
    }
    val controller = new MyController(stubControllerComponents())

    val actual = Operation.fromAction(controller.action)
    val expected = Operation("action")
      .summary("response headers")
      .response(
        swaggerDefaultResponse
          .content(Media.json[String])
          .header(Header[String]("x-string").description("description"))
          .header(Header[Int]("x-int"))
          .header(Header[Set[String]]("x-set-of-string"))
      )
    actual should === (expected)
  }

  test("ApiOperation with response headers but no response body") {
    @Api
    class MyController @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      @ApiOperation(
        value = "response headers",
        responseHeaders = Array(
          // ignored: response headers are only included if the response type is set
          new ResponseHeader(name = "x-string", response = classOf[String], description = "description"),
        )
      )
      def action = Action(NoContent)
    }
    val controller = new MyController(stubControllerComponents())

    val actual = Operation.fromAction(controller.action)
    val expected = Operation("action")
      .summary("response headers")
      .response(swaggerDefaultResponse)
    actual should === (expected)
  }

  test("ApiResponses") {
    @Api
    class MyController @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      @ApiResponses(Array(
        new ApiResponse(
          code = 201,
          message = "created",
          response = classOf[String],
          responseHeaders = Array(
            new ResponseHeader("Location", "location of the created object", response = classOf[URI])
          )
        ),
      ))
      def action = Action(NoContent)
    }
    val controller = new MyController(stubControllerComponents())

    val actual = Operation.fromAction(controller.action)
    val expected = Operation("action")
      .response(
        Response(201, "created")
          .content(Media.json[String])
          .header(Header[URI]("Location").description("location of the created object"))
      )
    actual should === (expected)
  }

  test("ApiOperation with ApiResponses") {
    case class Error(message: String)
    given ObjectSchema[Error] = Schema.derived

    @Api
    class MyController @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      @ApiOperation(value = "multiple responses", response = classOf[String])
      @ApiResponses(Array(
        new ApiResponse(code = 404, message = "not found", response = classOf[Error]),
        new ApiResponse(code = 0, message = "generic error", response = classOf[Error]),
      ))
      def action = Action(NoContent)
    }
    val controller = new MyController(stubControllerComponents())

    val actual = Operation.fromAction(controller.action)
    val expected = Operation("action")
      .summary("multiple responses")
      .response(swaggerDefaultResponse.content(Media.json[String]))
      .response(Response(404, "not found").content(Media.json[Error]))
      .response(Response.default("generic error").content(Media.json[Error]))
    actual should === (expected)
  }

  test("ApiResponse overrides ApiOperation response") {
    @Api
    class MyController @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      @ApiOperation(value = "overrides", code = 200, response = classOf[Int])
      @ApiResponses(Array(
        new ApiResponse(code = 200, message = "success", response = classOf[String], responseContainer = "set"),
      ))
      def action = Action(NoContent)
    }
    val controller = new MyController(stubControllerComponents())

    val actual = Operation.fromAction(controller.action)
    val expected = Operation("action")
      .summary("overrides")
      .response(Response(200, "success").content(Media.json[Set[String]]))
    actual should === (expected)
  }

  test("ApiParam") {
    @Api
    class MyController @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      def action(@ApiParam(
        name = "name",
        value = "description",
        hidden = false,
        required = true,
      ) p: Int) = Action(NoContent)
    }
    val controller = new MyController(stubControllerComponents())

    val actual = Operation.fromAction(controller.action)
    val expected = Operation("action")
      .param(Param.unknown[Int].name("name").description("description").required)
      .response(swaggerDefaultResponse)

    actual should === (expected)
  }

  test("ApiImplicitParams") {
    @Api
    class MyController @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
      @ApiImplicitParams(Array(
        new ApiImplicitParam(value = "request body", required = true, paramType = "body", dataTypeClass = classOf[Int]),
        new ApiImplicitParam(name = "header", value = "header param", paramType = "header", dataTypeClass = classOf[String]),
        new ApiImplicitParam(name = "query", paramType = "query", dataTypeClass = classOf[String]),
        new ApiImplicitParam(name = "path", paramType = "path", dataTypeClass = classOf[String]),
      ))
      def action = Action(NoContent)
    }
    val controller = new MyController(stubControllerComponents())

    val actual = Operation.fromAction(controller.action)
    val expected = Operation("action")
      .param(Param.header[String]("header").description("header param"))
      .param(Param.query[String]("query"))
      .param(Param.path[String]("path"))
      .body(RequestBody(Media.json[Int]).description("request body").required)
      .response(swaggerDefaultResponse)

    actual should === (expected)
  }

}
