package controllers

import com.github.dwickern.jsonschema.Schema
import com.github.dwickern.openapi.*
import models.{User, UserNotFound, UserRepository}
import play.api.libs.json.Json
import play.api.mvc.*

import java.net.URI
import javax.inject.{Inject, Singleton}
import scala.concurrent.ExecutionContext

@Singleton
class OperationController @Inject()(val controllerComponents: ControllerComponents, users: UserRepository)(using ExecutionContext) extends BaseController {

  private val createOperation = Operation("createUser")
    .tag("user")
    .summary("Create a user")
    .body(
      RequestBody(Media.json[User])
        .description("User properties to create")
        .required
    )
    .response(
      Response(CREATED, "Created user")
        .content(Media.json[User])
        .header(Header[URI](LOCATION))
    )

  def createUser = OpenApiAction(createOperation) { () =>
    Action.async(parse.json[User]) { implicit request =>
      users.create(request.body).map { user =>
        Created(Json.toJson(user))
          .withHeaders(LOCATION -> routes.OperationController.getUser(user.id.get).absoluteURL())
      }
    }
  }

  private val getAllOperation = Operation("getAllUsers")
    .tag("user")
    .summary("Get all users")
    .response(Response(OK).content(Media.json[List[User]]))

  def getAllUsers = OpenApiAction(getAllOperation) { () =>
    Action.async {
      users.fetchAll().map { users =>
        Ok(Json.toJson(users))
      }
    }
  }

  private val getByIdOperation = Operation("getUser")
    .tag("user")
    .summary("Get a user")
    .param(PathParam[Int]("id").required.description("User ID"))
    .response(Response(OK).content(Media.json[User]))
    .response(Response(NOT_FOUND, "User not found").content(Media.json[UserNotFound]))

  def getUser = OpenApiAction(getByIdOperation) { id =>
    Action.async {
      users.fetchById(id).map {
        case Right(user) => Ok(Json.toJson(user))
        case Left(notFound) => NotFound(Json.toJson(notFound))
      }
    }
  }

  private val updateOperation = Operation("updateUser")
    .tag("user")
    .summary("Update a user")
    .param(PathParam[Int]("id").required.description("User ID"))
    .body(
      RequestBody(Media.json[User])
        .description("User properties to update")
        .required
    )
    .response(Response(OK, "Updated user").content(Media.json[User]))
    .response(Response(NOT_FOUND, "User not found").content(Media.json[UserNotFound]))

  def updateUser = OpenApiAction(updateOperation) { id =>
    Action.async(parse.json[User]) { request =>
      users.update(id, request.body).map {
        case Right(user) => Ok(Json.toJson(user))
        case Left(notFound) => NotFound(Json.toJson(notFound))
      }
    }
  }

  private val deleteOperation = Operation("deleteUser")
    .tag("user")
    .summary("Delete a user")
    .param(PathParam[Int]("id").required.description("User ID"))
    .response(Response(NO_CONTENT).description("User was deleted"))
    .response(Response(NOT_FOUND).content(Media.json[UserNotFound]).description("User not found"))

  def deleteUser = OpenApiAction(deleteOperation) { id =>
    Action.async {
      users.delete(id).map {
        case Right(_) => NoContent
        case Left(notFound) => NotFound(Json.toJson(notFound))
      }
    }
  }

}
