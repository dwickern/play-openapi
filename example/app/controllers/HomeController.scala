package controllers

import play.api.mvc.*

import javax.inject.*

@Singleton
class HomeController @Inject()(val controllerComponents: ControllerComponents) extends BaseController {
  def index = Action(Redirect(routes.ApiController.swaggerUiIndex))
}
