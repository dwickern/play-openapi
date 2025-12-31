package controllers

import io.swagger.annotations.*
import models.{User, UserNotFound, UserRepository}
import play.api.libs.json.Json
import play.api.mvc.*

import java.net.URI
import javax.inject.{Inject, Singleton}
import scala.concurrent.ExecutionContext

@Singleton
@Api(tags = Array("swagger-users"))
class SwaggerController @Inject()(val controllerComponents: ControllerComponents, users: UserRepository)(using ExecutionContext) extends BaseController {

  @ApiOperation(
    nickname = "swaggerCreateUser",
    value = "Create a user",
    response = classOf[User],
    code = 201,
    responseHeaders = Array(
      new io.swagger.annotations.ResponseHeader("Location", response = classOf[URI]),
    ),
  )
  @ApiImplicitParams(Array(
    new ApiImplicitParam(value = "User properties to update", required = true, paramType = "body", dataTypeClass = classOf[User])
  ))
  def createUser() = Action.async(parse.json[User]) { implicit request =>
    users.create(request.body).map { user =>
      Created(Json.toJson(user))
        .withHeaders(LOCATION -> routes.SwaggerController.getUser(user.id.get).absoluteURL())
    }
  }

  @ApiOperation(nickname = "swaggerGetAllUsers", value = "Get all users", response = classOf[User], responseContainer = "List")
  def getAllUsers() = Action.async {
    users.fetchAll().map { users =>
      Ok(Json.toJson(users))
    }
  }

  @ApiOperation(nickname = "swaggerGetUser", value = "Get a user")
  @ApiResponses(Array(
    new ApiResponse(code = 404, message = "User not found", response = classOf[UserNotFound]),
  ))
  def getUser(@ApiParam(value = "User ID", required = true) id: Int) = Action.async {
    users.fetchById(id).map {
      case Right(user) => Ok(Json.toJson(user))
      case Left(notFound) => NotFound(Json.toJson(notFound))
    }
  }

  @ApiOperation(nickname = "swaggerUpdateUser", value = "Update a user")
  @ApiImplicitParams(Array(
    new ApiImplicitParam(value = "User properties to update", required = true, paramType = "body", dataTypeClass = classOf[User])
  ))
  @ApiResponses(Array(
    new ApiResponse(code = 404, message = "User not found", response = classOf[UserNotFound]),
  ))
  def updateUser(@ApiParam(value = "User ID", required = true) id: Int) = Action.async(parse.json[User]) { request =>
    users.update(id, request.body).map {
      case Right(user) => Ok(Json.toJson(user))
      case Left(notFound) => NotFound(Json.toJson(notFound))
    }
  }

  @ApiOperation(nickname = "swaggerDeleteUser", value = "Delete a user")
  @ApiResponses(Array(
    new ApiResponse(code = 204, message = "User was deleted"),
    new ApiResponse(code = 404, message = "User not found", response = classOf[UserNotFound]),
  ))
  def deleteUser(@ApiParam(value = "User ID", required = true) id: Int) = Action.async {
    users.delete(id).map {
      case Right(_) => NoContent
      case Left(notFound) => NotFound(Json.toJson(notFound))
    }
  }

}
