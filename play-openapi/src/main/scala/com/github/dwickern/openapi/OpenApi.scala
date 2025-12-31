package com.github.dwickern.openapi

import com.github.dwickern.jsonschema.Schema
import com.github.dwickern.openapi.internal.OperationMacros
import com.github.dwickern.openapi.internal.Utils.*
import play.api.libs.json.{JsObject, Json}
import sttp.apispec.Tag
import sttp.apispec.openapi.{Contact, Info, License, MediaType, Parameter, ParameterIn, ParameterStyle, PathItem, Header as AHeader, OpenAPI as AOpenAPI, Operation as AOperation, RequestBody as ARequestBody, Response as AResponse}

import scala.Tuple.:*
import scala.collection.immutable.ListMap

sealed trait Param[T] {
  protected type This[U] <: Param[U]
  protected def underlying: Parameter
  protected def mapUnderlying(f: Parameter => Parameter): This[T]

  override def toString: String = debugToString(this)

  def isHidden: Boolean
  def isIncluded: Boolean = underlying.name != null && underlying.in != null && !isHidden
  def toParameter: Parameter = underlying
  
  def name(value: String): This[T] = mapUnderlying(_.name(value))
  def description(value: String): This[T] = mapUnderlying(_.description(value))
  def required: This[T] = mapUnderlying(_.required(true))
  def deprecated: This[T] = mapUnderlying(_.deprecated(true))
  def hidden: This[T]
}

object Param {
  def unknown[T: Schema]: UnknownParam[T] = UnknownParam[T]()
  def unknown[T](content: Media[T]): UnknownParam[T] = UnknownParam[T](content)
  def path[T: Schema](name: String): PathParam[T] = PathParam[T](name)
  def path[T](name: String, content: Media[T]): PathParam[T] = PathParam(name, content)
  def query[T: Schema](name: String): QueryParam[T] = QueryParam[T](name)
  def query[T](name: String, content: Media[T]): QueryParam[T] = QueryParam(name, content)
  def header[T: Schema](name: String): HeaderParam[T] = HeaderParam[T](name)
  def header[T](name: String, content: Media[T]): HeaderParam[T] = HeaderParam(name, content)
  def cookie[T: Schema](name: String): CookieParam[T] = CookieParam[T](name)
  def cookie[T](name: String, content: Media[T]): CookieParam[T] = CookieParam(name, content)
}

sealed trait PositionalParam[T] extends Param[T] {
  protected type This[U] <: PositionalParam[U]

  def inPath: PathParam[T] = PathParam(underlying.in(ParameterIn.Path))
  def inQuery: QueryParam[T] = QueryParam(underlying.in(ParameterIn.Query))
}

sealed trait NonPositionalParam[T] extends Param[T] {
  protected type This[U] <: NonPositionalParam[U]
}

case class PathParam[T] private[openapi] (underlying: Parameter, isHidden: Boolean = false) extends PositionalParam[T] {
  protected type This[U] = PathParam[U]
  protected def mapUnderlying(f: Parameter => Parameter): This[T] = copy(underlying = f(underlying))

  // path parameters are always required
  override def toParameter: Parameter = underlying.required(true)
  override def inPath: This[T] = this
  def hidden: This[T] = copy(isHidden = true)
  def matrixStyle: This[T] = mapUnderlying(_.style(ParameterStyle.Matrix))
  def labelStyle: This[T] = mapUnderlying(_.style(ParameterStyle.Label))
  def simpleStyle: This[T] = mapUnderlying(_.style(ParameterStyle.Simple))
}
object PathParam {
  def apply[T: Schema]: PathParam[T] = apply(name = null)
  def apply[T: Schema](name: String): PathParam[T] = PathParam[T](Parameter(name, ParameterIn.Path, schema = Some(Schema.of[T].toSchemaLike)))
  def apply[T](name: String, content: Media[T]): PathParam[T] = PathParam[T](Parameter(name, ParameterIn.Path, schema = None, content = content.toListMap))
}

case class QueryParam[T] private[openapi] (underlying: Parameter, isHidden: Boolean = false) extends PositionalParam[T] {
  protected type This[U] = QueryParam[U]
  protected def mapUnderlying(f: Parameter => Parameter): This[T] = copy(underlying = f(underlying))

  override def inQuery: This[T] = this
  def hidden: This[T] = copy(isHidden = true)
  def allowEmptyValue: This[T] = mapUnderlying(_.allowEmptyValue(true))
  def formStyle: This[T] = mapUnderlying(_.style(ParameterStyle.Form))
  def spaceDelimitedStyle: This[T] = mapUnderlying(_.style(ParameterStyle.SpaceDelimited))
  def pipeDelimitedStyle: This[T] = mapUnderlying(_.style(ParameterStyle.PipeDelimited))
  def deepObjectStyle: This[T] = mapUnderlying(_.style(ParameterStyle.DeepObject))
}
object QueryParam {
  def apply[T: Schema]: QueryParam[T] = apply(name = null)
  def apply[T: Schema](name: String): QueryParam[T] = QueryParam[T](Parameter(name, ParameterIn.Query, schema = Some(Schema.of[T].toSchemaLike)))
  def apply[T](name: String, content: Media[T]): QueryParam[T] = QueryParam[T](Parameter(name, ParameterIn.Query, schema = None, content = content.toListMap))
}

case class UnknownParam[T] (underlying: Parameter, isHidden: Boolean = false) extends PositionalParam[T] {
  protected type This[U] = UnknownParam[U]
  protected def mapUnderlying(f: Parameter => Parameter): This[T] = UnknownParam(f(underlying))

  def hidden: This[T] = copy(isHidden = true)
}
object UnknownParam {
  def apply[T: Schema](): UnknownParam[T] = UnknownParam(Parameter(name = null, in = null, schema = Some(Schema.of[T].toSchemaLike)))
  def apply[T](content: Media[T]): UnknownParam[T] = UnknownParam(Parameter(name = null, in = null, schema = None, content = content.toListMap))
}

case class HeaderParam[T] private (underlying: Parameter, isHidden: Boolean = false) extends NonPositionalParam[T] {
  protected type This[U] = HeaderParam[U]
  protected def mapUnderlying(f: Parameter => Parameter): This[T] = HeaderParam(f(underlying))

  def hidden: This[T] = copy(isHidden = true)
}
object HeaderParam {
  def apply[T: Schema]: HeaderParam[T] = apply(null)
  def apply[T: Schema](name: String): HeaderParam[T] = HeaderParam[T](Parameter(name, ParameterIn.Header, schema = Some(Schema.of[T].toSchemaLike)))
  def apply[T](name: String, content: Media[T]): HeaderParam[T] = HeaderParam[T](Parameter(name, ParameterIn.Header, schema = None, content = content.toListMap))
}

case class CookieParam[T] private (underlying: Parameter, isHidden: Boolean = false) extends NonPositionalParam[T] {
  protected type This[U] = CookieParam[U]
  protected def mapUnderlying(f: Parameter => Parameter): This[T] = CookieParam(f(underlying))

  def hidden: This[T] = copy(isHidden = true)
}
object CookieParam {
  def apply[T: Schema]: CookieParam[T] = apply(null)
  def apply[T: Schema](name: String): CookieParam[T] = CookieParam[T](Parameter(name, ParameterIn.Cookie, schema = Some(Schema.of[T].toSchemaLike)))
  def apply[T](name: String, content: Media[T]): CookieParam[T] = CookieParam[T](Parameter(name, ParameterIn.Cookie, schema = None, content = content.toListMap))
}

case class Media[T] private (mediaType: String, underlying: MediaType) {
  private def mapUnderlying(f: MediaType => MediaType): Media[T] = Media(mediaType, f(underlying))

  override def productPrefix: String = ""
  override def toString: String = debugToString(this)

  def toListMap: ListMap[String, MediaType] = ListMap(mediaType -> underlying)
}
object Media {
  def apply[T: Schema](mediaType: String): Media[T] = Media(mediaType, MediaType(Some(Schema.of[T].toSchemaLike)))
  def json[T: Schema]: Media[T] = apply[T]("application/json")
}

case class RequestBody private (underlying: ARequestBody) {
  private def mapUnderlying(f: ARequestBody => ARequestBody): RequestBody = RequestBody(f(underlying))

  override def productPrefix: String = ""
  override def toString: String = debugToString(this)

  def description(value: String): RequestBody = mapUnderlying(_.copy(description = Some(value)))
  def required: RequestBody = mapUnderlying(_.required(true))
  def content(media: Media[?]): RequestBody = mapUnderlying(_.addMediaType(media.mediaType, media.underlying))
}
object RequestBody {
  def apply(media: Media[?]): RequestBody = RequestBody(ARequestBody(content = media.toListMap))
}

case class Header private (name: String, underlying: AHeader) {
  private def mapUnderlying(f: AHeader => AHeader): Header = copy(underlying = f(underlying))

  override def productPrefix: String = ""
  override def toString: String = debugToString(this)

  def description(value: String): Header = mapUnderlying(_.description(value))
  def required: Header = mapUnderlying(_.required(true))
  def deprecated: Header = mapUnderlying(_.deprecated(true))
  def allowEmptyValue: Header = mapUnderlying(_.allowEmptyValue(true))
  def explode: Header = mapUnderlying(_.explode(true))
  def allowReserved: Header = mapUnderlying(_.allowReserved(true))
}
object Header {
  def apply[T: Schema](name: String): Header = Header(name, AHeader(schema = Some(Schema.of[T].toSchemaLike)))
  def apply[T](name: String, media: Media[T]): Header = Header(name, AHeader(content = media.toListMap))
}

case class Response private (status: Option[Int], underlying: AResponse) {
  private def mapUnderlying(f: AResponse => AResponse): Response = copy(underlying = f(underlying))

  override def productPrefix: String = ""
  override def toString: String = debugToString(this)

  def description(value: String): Response = mapUnderlying(_.description(value))
  def content(media: Media[?]): Response = mapUnderlying(_.addMediaType(media.mediaType, media.underlying))
  def header(header: Header): Response = mapUnderlying(_.addHeader(header.name, header.underlying))
}
object Response {
  def apply(status: Int): Response = Response(status = Some(status), AResponse.Empty)
  def apply(status: Int, description: String): Response = Response(status = Some(status), AResponse(description))

  val default: Response = Response(None, AResponse.Empty)
  def default(description: String): Response = Response(None, AResponse(description))
}

enum HttpVerb {
  case GET, POST, PUT, PATCH, DELETE, HEAD, OPTIONS
}

case class Operation[Params <: Tuple] private (
  verb: Option[HttpVerb],
  path: Option[String],
  hidden: Boolean,
  positionalParams: Vector[PositionalParam[?]],
  otherParams: Vector[NonPositionalParam[?]],
  underlying: AOperation,
) {
  private def mapUnderlying(f: AOperation => AOperation): Operation[Params] = copy(underlying = f(underlying))

  def toOperation: AOperation = {
    val params = (positionalParams ++ otherParams)
      .filter(_.isIncluded)
      .map(p => Right(p.toParameter))

    underlying.ensureResponse.copy(
      parameters = underlying.parameters ++ params,
    )
  }

  override def productPrefix: String = ""
  override def toString: String = debugToString(this)

  def path(value: String): Operation[Params] = copy(path = Some(value))
  def verb(value: HttpVerb): Operation[Params] = copy(verb = Some(value))
  def operationId(value: String): Operation[Params] = mapUnderlying(_.operationId(value))
  def summary(value: String): Operation[Params] = mapUnderlying(_.summary(value))
  def description(value: String): Operation[Params] = mapUnderlying(_.description(value))
  def tag(value: String): Operation[Params] = mapUnderlying(_.addTag(value))
  def tags(value: String*): Operation[Params] = mapUnderlying(api => api.copy(tags = api.tags ++ value))
  def param[T: Schema]: Operation[Params :* T] = param(Param.unknown[T])
  def param[T](param: PositionalParam[T]): Operation[Params :* T] = copy(positionalParams = positionalParams :+ param)
  def param[T](param: NonPositionalParam[T]): Operation[Params] = copy(otherParams = otherParams :+ param)
  def updateParam[T](idx: Int, f: PositionalParam[T] => PositionalParam[T]): Operation[Params] = {
    positionalParams.lift(idx).fold(this) { param =>
      copy(positionalParams = positionalParams.updated(idx, f(param.asInstanceOf[PositionalParam[T]])))
    }
  }
  def body(body: RequestBody): Operation[Params] = mapUnderlying(_.requestBody(body.underlying))
  def response(response: Response): Operation[Params] = response.status match {
    case Some(status) => mapUnderlying(_.addResponse(status, response.underlying))
    case None => mapUnderlying(_.addDefaultResponse(response.underlying))
  }
}
object Operation {
  val empty: Operation[EmptyTuple] = Operation(None, None, false, Vector.empty, Vector.empty, AOperation.Empty)
  val hidden: Operation[EmptyTuple] = empty.copy(hidden = true)
  def apply(operationId: String): Operation[EmptyTuple] = empty.operationId(operationId)

  inline def fromAction(inline action: Any): Operation[?] = ${ OperationMacros.fromActionMacro('action) }
}

case class OpenApi private (underlying: AOpenAPI) {
  private def mapUnderlying(f: AOpenAPI => AOpenAPI): OpenApi = OpenApi(f(underlying))
  private def mapUnderlyingInfo(f: Info => Info): OpenApi = mapUnderlying(api => api.copy(info = f(api.info)))

  override def productPrefix: String = ""
  override def toString: String = s"OpenApi(${Json.prettyPrint(toJson)})"

  def toJson: JsObject = {
    import com.github.dwickern.apispec.play.given
    Json.toJsObject(underlying)
  }
  def toJson_3_0_3: JsObject = {
    import com.github.dwickern.apispec.play_openapi_3_0_3.given
    Json.toJsObject(underlying.openapi("3.0.3"))
  }

  def title(value: String): OpenApi = mapUnderlyingInfo(_.title(value))
  def description(value: String): OpenApi = mapUnderlyingInfo(_.description(value))
  def summary(value: String): OpenApi = mapUnderlyingInfo(_.summary(value))
  def version(value: String): OpenApi = mapUnderlyingInfo(_.version(value))
  def termsOfService(value: String): OpenApi = mapUnderlyingInfo(_.termsOfService(value))
  def contact(name: Option[String], email: Option[String], url: Option[String]): OpenApi = mapUnderlyingInfo(_.contact(Contact(name, email, url)))
  def license(name: String, url: Option[String]): OpenApi = mapUnderlyingInfo(_.license(License(name, url)))
  def tag(name: String, description: Option[String]): OpenApi = mapUnderlying(api => api.copy(tags = api.tags :+ Tag(name, description)))

  def operation(operation: Operation[?]): OpenApi = operation match {
    case Operation(Some(verb), Some(path), false, _, _, _) =>
      val op = operation.toOperation
      val pathItem = verb match {
        case HttpVerb.GET => PathItem(get = Some(op))
        case HttpVerb.POST => PathItem(post = Some(op))
        case HttpVerb.PUT => PathItem(put = Some(op))
        case HttpVerb.PATCH => PathItem(patch = Some(op))
        case HttpVerb.DELETE => PathItem(delete = Some(op))
        case HttpVerb.HEAD => PathItem(head = Some(op))
        case HttpVerb.OPTIONS => PathItem(options = Some(op))
      }
      mapUnderlying(_.addPathItem(path, pathItem))

    case _ => this
  }
}
object OpenApi {
  val empty: OpenApi = apply(title = "", version = "")
  def apply(title: String, version: String): OpenApi = OpenApi(AOpenAPI(info = Info(title, version)))
}
