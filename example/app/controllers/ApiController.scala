package controllers

import openapi.GeneratedRouteInfo
import play.api.libs.json.Json
import play.api.mvc.{BaseController, ControllerComponents, RequestHeader}

import javax.inject.{Inject, Provider, Singleton}

@Singleton
class ApiController @Inject()(val controllerComponents: ControllerComponents, assets: Assets, info: Provider[GeneratedRouteInfo]) extends BaseController {

  def spec = Action { implicit rh: RequestHeader =>
    val openApi = info.get.openApi
      .title("Play OpenAPI example")
      .version("0.0.1")
    Ok(Json.prettyPrint(openApi.toJson))
  }

  def swaggerUiIndex = Action {
    Ok(views.html.api())
  }
  def swaggerUiAsset(file: String) = assets.at(path="/public/lib/swagger-ui", file)
}
