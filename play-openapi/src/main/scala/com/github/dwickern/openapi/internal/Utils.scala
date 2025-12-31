package com.github.dwickern.openapi.internal

import com.github.dwickern.apispec.play.given
import com.github.dwickern.macros.NameOf.nameOfType
import com.github.dwickern.openapi.*
import play.api.libs.json.Json
import play.api.libs.json.Json.obj
import sttp.apispec.ExtensionValue
import sttp.apispec.openapi.{Parameter, Operation as AOperation, Response as AResponse}

/**
 * Provides better `toString`s
 *
 * The default `toString`s are not very useful:
 * ```
 * MediaType(Some(Schema(None,None,None,None,None,None,None,None,None,None,None,None,None,None,None,None,
 * Some(List(string)),None,None,None,List(),List(),List(),None,None,None,None,ListMap(),None,None,None,
 * None,None,None,None,None,None,None,None,None,None,None,None,None,None,None,None,List(),ListMap(),None,
 * ListMap(),ListMap(),None,None,None,None,ListMap())),None,ListMap(),ListMap(),ListMap()))
 * ```
 *
 * Classes should also override `productPrefix` in order to display properly in Scalatest.
 */
private[openapi] object Utils {
  def debugToString(param: Param[?]): String =
    s"${nameOfType[Param[?]]}(${Json.toJsObject(debugParameter(param))})"

  def debugToString(media: Media[?]): String =
    s"${nameOfType[Media[?]]}(${obj(media.mediaType -> media.underlying)})"

  def debugToString(header: RequestBody): String =
    s"${nameOfType[RequestBody]}(${Json.toJsObject(header.underlying)})"

  def debugToString(header: Header): String =
    s"${nameOfType[Header]}(${obj(header.name -> header.underlying)})"

  def debugToString(response: Response): String =
    s"${nameOfType[Response]}(${obj(response.status.fold("default")(_.toString) -> Json.toJsObject(response.underlying))})"

  def debugToString(operation: Operation[?]): String =
    s"${nameOfType[Operation[?]]}(${Json.toJsObject(debugOperation(operation))})"

  private def debugParameter(param: Param[?]): Parameter =
    param.toParameter.withHidden(param.isHidden)

  private def debugOperation(operation: Operation[?]): AOperation = {
    import operation.*
    // include any unknown params
    val params = underlying.parameters ++ (positionalParams ++ otherParams).map(p => Right(debugParameter(p)))
    underlying
      .ensureResponse
      .copy(parameters = params)
      .withVerb(verb)
      .withPath(path)
      .withHidden(hidden)
  }

  extension (underlying: Parameter) {
    private def withHidden(hidden: Boolean): Parameter =
      if (hidden) underlying.addExtension("hidden", ExtensionValue("true")) else underlying
  }

  extension (underlying: AOperation) {
    // The Responses Object MUST contain at least one response code
    def ensureResponse: AOperation = {
      if (underlying.responses.responses.nonEmpty) underlying
      else underlying.addDefaultResponse(AResponse.Empty)
    }

    private def withVerb(verb: Option[HttpVerb]): AOperation =
      verb.fold(underlying)(v => underlying.addExtension("verb", ExtensionValue(v.toString)))

    private def withPath(path: Option[String]): AOperation =
      path.fold(underlying)(p => underlying.addExtension("path", ExtensionValue(p)))

    private def withHidden(hidden: Boolean): AOperation =
      if (hidden) underlying.addExtension("hidden", ExtensionValue("true")) else underlying
  }
}
