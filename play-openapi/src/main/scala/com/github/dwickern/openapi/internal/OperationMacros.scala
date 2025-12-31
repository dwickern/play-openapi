package com.github.dwickern.openapi.internal

import com.github.dwickern.internal.AnnotationMacros.{*, given}
import com.github.dwickern.internal.ReportContext
import com.github.dwickern.jsonschema.Schema
import com.github.dwickern.openapi.*
import play.api.mvc.EssentialAction

import scala.annotation.tailrec
import scala.quoted.*

object OperationMacros {
  def fromActionMacro(expr: Expr[Any])(using Quotes): Expr[Operation[?]] = {
    import quotes.reflect.*

    extension (select: quotes.reflect.Select) {
      def returnType: TypeRepr = select.symbol.tree match {
        case DefDef(_, _, tpt, _) => tpt.tpe
        case ValDef(_, tpt, _) => tpt.tpe
        case _ => select.tpe
      }
    }

    @tailrec def findAction(tree: Tree): Either[Expr[OpenApiAction], (Symbol, Symbol)] = tree match {
      case select @ Select(qualifier, method) =>
        if (qualifier.tpe <:< TypeRepr.of[OpenApiAction]) {
          Left(qualifier.asExprOf[OpenApiAction])
        } else if (select.returnType <:< TypeRepr.of[EssentialAction]) {
          Right((qualifier.tpe.typeSymbol, select.symbol))
        } else {
          report.errorAndAbort("Failed to find Action type for expression", select.pos)
        }

      case Block(List(DefDef(_, _, _, Some(term))), Closure(_, _)) =>
        findAction(term)
      case Apply(term, _) =>
        findAction(term)
      case Inlined(_, _, term) =>
        findAction(term)
      case Block(List(stmt), _) =>
        findAction(stmt)
      case _ =>
        report.errorAndAbort("Failed to find Action for expression")
    }

    findAction(expr.asTerm) match {
      case Left(action) =>
        '{ $action.spec }
      case Right((owner, action)) =>
        fromSwaggerAnnotations(owner, action).build
    }
  }

  private def fromSwaggerAnnotations(using Quotes)(owner: quotes.reflect.Symbol, method: quotes.reflect.Symbol): OperationBuilder = {
    notImplemented(owner.annot[io.swagger.annotations.ApiResponses])
    notImplemented(owner.annot[io.swagger.annotations.SwaggerDefinition])

    val operation =
      apiAnnotation(owner) ++
      apiOperationAnnotation(method) ++
      apiParamsAnnotations(method) ++
      apiImplicitParamsAnnotation(method) ++
      apiResponsesAnnotation(method)

    // swagger default response if no other response is defined
    // https://github.com/swagger-api/swagger-core/blob/v1.6.16/modules/swagger-jaxrs/src/main/java/io/swagger/jaxrs/Reader.java#L954-L957
    def defaultResponse = ResponseBuilder(
      status = 200,
      description = Some(Expr("successful operation")),
    )
    val defaults = OperationBuilder(
      operationId = Some(Expr(method.name)),
      responses = Option.when(operation.responses.isEmpty)(defaultResponse).toList
    )
    operation ++ defaults
  }

  private def apiAnnotation(using Quotes)(symbol: quotes.reflect.Symbol): OperationBuilder = {
    symbol.annot[io.swagger.annotations.Api].fold(OperationBuilder(hidden = true)) { api =>
      api.notImplemented(_.produces)
      api.notImplemented(_.consumes)
      api.notImplemented(_.protocols)
      api.notImplemented(_.authorizations)
      OperationBuilder(
        tags = api.exprFor(_.tags)
          .orElse(api.exprFor(_.value).map(tag => '{ Array($tag) })),
        hidden = api.exprFor(_.hidden).flatMap(_.value).contains(true),
      )
    }
  }

  private def apiOperationAnnotation(using Quotes)(symbol: quotes.reflect.Symbol): OperationBuilder = {
    import quotes.reflect.*

    symbol.annot[io.swagger.annotations.ApiOperation].fold(OperationBuilder.empty) { apiOperation =>
      val status = apiOperation.exprFor(_.code).flatMap(_.value).getOrElse(200)

      val response: Option[ResponseBuilder] = getResponseType(apiOperation, allowMap = true).map { responseType =>
        ResponseBuilder(
          status = status,
          schema = Some(responseType),

          // response headers are only included if the response type is set
          // https://github.com/swagger-api/swagger-core/blob/v1.6.16/modules/swagger-jaxrs/src/main/java/io/swagger/jaxrs/Reader.java#L865
          headers = apiResponseHeaders(apiOperation.exprFor(_.responseHeaders())),

          // default response description
          // https://github.com/swagger-api/swagger-core/blob/v1.6.16/modules/swagger-jaxrs/src/main/java/io/swagger/jaxrs/Reader.java#L870
          description = Some(Expr("successful operation")),
        )
      }

      apiOperation.notImplemented(_.responseReference)
      apiOperation.notImplemented(_.produces)
      apiOperation.notImplemented(_.consumes)
      apiOperation.notImplemented(_.protocols)
      apiOperation.notImplemented(_.authorizations)
      apiOperation.notImplemented(_.extensions)
      apiOperation.notImplemented(_.ignoreJsonView)

      OperationBuilder(
        operationId = apiOperation.exprFor(_.nickname),
        verb = apiOperation.exprFor(_.httpMethod),
        summary = apiOperation.exprFor(_.value),
        description = apiOperation.exprFor(_.notes),
        tags = apiOperation.exprFor(_.tags),
        hidden = apiOperation.exprFor(_.hidden).flatMap(_.value).contains(true),
        responses = response.toList,
      )
    }
  }

  private def apiParamsAnnotations(using Quotes)(method: quotes.reflect.Symbol): OperationBuilder = {
    import quotes.reflect.*
    val params = method.paramSymss.flatten.map { param =>
      given ReportContext = ReportContext.fromPos(param.tree.pos)
      param.tree match {
        case v: ValDef =>
          val paramType: Type[?] = v.tpt.tpe.asType
          paramType match {
            case '[t] =>
              apiParamAnnotation[t](param)
          }
        case tree =>
          ReportContext.errorAndAbort(s"Expected ValDef for method ${method.name}, parameter ${param.name}")
      }
    }
    OperationBuilder(params = params)
  }

  private def apiParamAnnotation[T: Type](using Quotes, ReportContext)(symbol: quotes.reflect.Symbol): ParamBuilder[T] = {
    import quotes.reflect.*
    val paramType = SchemaBuilder[T]()
    symbol.annot[io.swagger.annotations.ApiParam].fold(ParamBuilder(paramType)) { apiParam =>
      apiParam.notImplemented(_.defaultValue)
      apiParam.notImplemented(_.allowableValues)
      apiParam.notImplemented(_.access)
      apiParam.notImplemented(_.allowMultiple)
      apiParam.notImplemented(_.example)
      apiParam.notImplemented(_.examples)
      apiParam.notImplemented(_.`type`)
      apiParam.notImplemented(_.format)
      apiParam.notImplemented(_.allowEmptyValue)
      apiParam.notImplemented(_.readOnly)
      apiParam.notImplemented(_.collectionFormat)
      ParamBuilder(
        paramType = paramType,
        name = apiParam.exprFor(_.name),
        description = apiParam.exprFor(_.value),
        hidden = apiParam.exprFor(_.hidden).flatMap(_.value).contains(true),
        required = apiParam.exprFor(_.required).flatMap(_.value).contains(true),
      )
    }
  }

  private def apiImplicitParamsAnnotation[T: Type](using Quotes)(symbol: quotes.reflect.Symbol): OperationBuilder = {
    symbol.annot[io.swagger.annotations.ApiImplicitParams].toList
      .flatMap(_.exprFor(_.value))
      .flatMap { case ArrayOf(items) => items }
      .map(apiImplicitParam)
      .fold(OperationBuilder.empty)(_ ++ _)
  }

  private def apiImplicitParam(param: Expr[io.swagger.annotations.ApiImplicitParam])(using Quotes): OperationBuilder = {
    import quotes.reflect.*

    val schema = {
      param.exprFor[Class[?]](_.dataTypeClass).map { case expr @ classOf('[t]) =>
        given ReportContext = ReportContext.fromExpr(expr)
        SchemaBuilder[t]()
      }.orElse {
        // https://github.com/swagger-api/swagger-core/blob/v1.6.16/modules/swagger-core/src/main/java/io/swagger/util/ReflectionUtils.java#L28
        param.notImplemented(_.dataType)
        None
      }.getOrElse {
        // data type defaults to string if unspecified
        // https://github.com/swagger-api/swagger-core/blob/v1.6.16/modules/swagger-jaxrs/src/main/java/io/swagger/jaxrs/Reader.java#L485
        given ReportContext = ReportContext.fromExpr(param)
        SchemaBuilder[String]()
      }
    }

    param.notImplemented(_.defaultValue)
    param.notImplemented(_.allowableValues)
    param.notImplemented(_.access)
    param.notImplemented(_.allowMultiple)
    param.notImplemented(_.`type`)
    param.notImplemented(_.format)
    param.notImplemented(_.allowEmptyValue)
    param.notImplemented(_.readOnly)
    param.notImplemented(_.collectionFormat)

    def description = param.exprFor(_.value)
    def required = param.exprFor(_.required).flatMap(_.value).contains(true)

    def paramIn(in: ParamIn): ParamBuilder[?] = {
      param.exprFor(_.examples).foreach { expr =>
        report.warning("@ApiImplicitParam(examples = ???) is only valid for body parameters", expr)
      }
      param.notImplemented(_.example)
      ParamBuilder(
        paramType = schema,
        in = Some(in),
        name = param.exprFor(_.name),
        description = description,
        required = required,
      )
    }
    def inBody: RequestBodyBuilder = {
      param.exprFor(_.name).foreach { expr =>
        report.warning("@ApiImplicitParam(name = ???) is only valid for non-body parameters", expr)
      }
      param.exprFor(_.example).foreach { expr =>
        report.warning("@ApiImplicitParam(example = ???) is only valid for non-body parameters", expr)
      }
      param.notImplemented(_.examples)
      RequestBodyBuilder(
        schema = schema,
        description = description,
        required = required,
      )
    }

    param.exprFor(_.paramType) match {
      case Some(paramType) =>
        // https://github.com/swagger-api/swagger-core/blob/v1.6.16/modules/swagger-jaxrs/src/main/java/io/swagger/jaxrs/Reader.java#L466-L475
        paramType.valueOrAbort.toLowerCase match {
          case "path" =>
            OperationBuilder(params = List(paramIn(ParamIn.Path)))
          case "query" =>
            OperationBuilder(params = List(paramIn(ParamIn.Query)))
          case "header" =>
            OperationBuilder(params = List(paramIn(ParamIn.Header)))
          case "body" =>
            OperationBuilder(body = Some(inBody))
          case value @ ("form" | "formdata") =>
            report.warning(s"Implicit parameter type not implemented: $value", paramType)
            OperationBuilder.empty
          case value =>
            report.warning(s"Implicit parameter type not valid: $value", paramType)
            OperationBuilder.empty
        }
      case None =>
        report.warning("Implicit parameter type is missing", param)
        OperationBuilder.empty
    }
  }

  private def apiResponsesAnnotation[T: Type](using Quotes)(symbol: quotes.reflect.Symbol): OperationBuilder = {
    val apiResponses = symbol.annot[io.swagger.annotations.ApiResponses].toList
      .flatMap(_.exprFor(_.value))
      .flatMap { case ArrayOf(items) => items }

    OperationBuilder(
      responses = apiResponses.map(apiResponse),
    )
  }

  private def apiResponse(apiResponse: Expr[io.swagger.annotations.ApiResponse])(using Quotes): ResponseBuilder = {
    apiResponse.notImplemented(_.reference)
    apiResponse.notImplemented(_.examples)
    ResponseBuilder(
      status = apiResponse.exprFor(_.code).flatMap(_.value).getOrElse(200),
      schema = getResponseType(apiResponse, allowMap = true),
      description = apiResponse.exprFor(_.message),
      headers = apiResponseHeaders(apiResponse.exprFor(_.responseHeaders)),
    )
  }

  private def apiResponseHeaders(responseHeaders: Option[Expr[Array[io.swagger.annotations.ResponseHeader]]])(using Quotes): List[ResponseHeaderBuilder[?]] = {
    responseHeaders.toList
      .flatMap { case ArrayOf(items) => items }
      .flatMap(apiResponseHeader)
  }

  private def apiResponseHeader(responseHeader: Expr[io.swagger.annotations.ResponseHeader])(using Quotes): Option[ResponseHeaderBuilder[?]] = {
    for {
      // name and type are both required, otherwise the header is ignored
      // https://github.com/swagger-api/swagger-core/blob/v1.6.16/modules/swagger-jaxrs/src/main/java/io/swagger/jaxrs/Reader.java#L744-L751
      name <- responseHeader.exprFor(_.name)
      responseType <- getResponseType(responseHeader, allowMap = false)
    } yield {
      ResponseHeaderBuilder(
        name = name,
        responseType = responseType,
        description = responseHeader.exprFor(_.description),
      )
    }
  }

  /**
   * [[io.swagger.annotations.ApiOperation]]
   * [[io.swagger.annotations.ApiResponse]]
   * [[io.swagger.annotations.ResponseHeader]]
   */
  private type AnnotationWithResponse = java.lang.annotation.Annotation with {
    def response: Class[?]
    def responseContainer: String
  }

  private def getResponseType[T <: AnnotationWithResponse: Type](annotation: Expr[T], allowMap: Boolean)(using Quotes): Option[SchemaBuilder[?]] = {
    for {
      case expr @ classOf('[t]) <- annotation.exprForName[Class[?]]("response")
      case '[ct] <- Some(wrapContainer[t](annotation.exprForName[String]("responseContainer"), allowMap))
    } yield {
      given ReportContext = ReportContext.fromExpr(expr)
      SchemaBuilder[ct]()
    }
  }

  private def wrapContainer[T: Type](responseContainer: Option[Expr[String]], allowMap: Boolean)(using Quotes): Type[?] = {
    import quotes.reflect.*
    responseContainer.fold(Type.of[T]) { container =>
      // https://github.com/swagger-api/swagger-core/blob/v1.6.16/modules/swagger-jaxrs/src/main/java/io/swagger/jaxrs/Reader.java#L1156-L1182
      container.valueOrAbort.toLowerCase match {
        case "list" => Type.of[List[T]]
        case "array" => Type.of[Array[T]] // undocumented
        case "set" => Type.of[Set[T]]
        case "map" if allowMap => Type.of[Map[String, T]]
        case value =>
          val validValues =
            if (allowMap) """"List", "Set", "Map""""
            else """"List", "Set""""
          report.warning(s"""Unsupported responseContainer: "$value" (valid values: $validValues)""", container)
          Type.of[T]
      }
    }
  }

  private case class OperationBuilder(
    operationId: Option[Expr[String]] = None,
    verb: Option[Expr[String]] = None,
    summary: Option[Expr[String]] = None,
    description: Option[Expr[String]] = None,
    tags: Option[Expr[Array[String]]] = None,
    code: Option[Int] = None,
    hidden: Boolean = false,
    params: List[ParamBuilder[?]] = Nil,
    body: Option[RequestBodyBuilder] = None,
    responses: List[ResponseBuilder] = Nil,
  ) {
    infix def ++ (other: OperationBuilder): OperationBuilder = OperationBuilder(
      operationId = operationId.orElse(other.operationId),
      verb = verb.orElse(other.verb),
      summary = summary.orElse(other.summary),
      description = description.orElse(other.description),
      tags = tags.orElse(other.tags),
      code = code.orElse(other.code),
      hidden = hidden || other.hidden,
      params = params ++ other.params,
      body = body.orElse(other.body),
      responses = responses ++ other.responses,
    )

    def build(using Quotes): Expr[Operation[?]] = {
      if (hidden) '{ Operation.hidden }
      else {
        var operation: Expr[Operation[?]] = '{ Operation.empty }
        verb.foreach { value =>
          operation = '{ $operation.verb(HttpVerb.valueOf(${value})) }
        }
        summary.foreach { value =>
          operation = '{ $operation.summary(${value}) }
        }
        description.foreach { value =>
          operation = '{ $operation.description(${value}) }
        }
        operationId.foreach { value =>
          operation = '{ $operation.operationId(${value}) }
        }
        tags.foreach { values =>
          operation = '{ $operation.tags(${values}*) }
        }
        params.filterNot(_.hidden).foreach { builder =>
          operation = builder.build match {
            case param if param.isExprOf[PositionalParam[?]] =>
              '{ $operation.param(${param.asExprOf[PositionalParam[?]]}) }
            case param =>
              '{ $operation.param(${param.asExprOf[NonPositionalParam[?]]}) }
          }
        }
        body.foreach { body =>
          operation = '{ $operation.body(${body.build}) }
        }
        responses.foreach { response =>
          operation = '{ $operation.response(${response.build}) }
        }
        operation
      }
    }
  }
  private object OperationBuilder {
    final val empty: OperationBuilder = OperationBuilder()
  }

  private enum ParamIn {
    case Path, Query, Header, Cookie
  }

  private case class ParamBuilder[T](
    paramType: SchemaBuilder[T],
    in: Option[ParamIn] = None,
    name: Option[Expr[String]] = None,
    description: Option[Expr[String]] = None,
    required: Boolean = false,
    hidden: Boolean = false,
  )(using Quotes) {
    def build: Expr[Param[?]] = {
      import paramType.given
      val schema = paramType.build
      var param: Expr[Param[T]] = in.fold('{ UnknownParam[T]()(using $schema) }) {
        case ParamIn.Path => '{ PathParam[T](using $schema) }
        case ParamIn.Query => '{ QueryParam[T](using $schema) }
        case ParamIn.Header => '{ HeaderParam[T](using $schema) }
        case ParamIn.Cookie => '{ CookieParam[T](using $schema) }
      }
      name.foreach { value =>
        param = '{ $param.name($value) }
      }
      description.foreach { value =>
        param = '{ $param.description($value) }
      }
      if (required) {
        param = '{ $param.required }
      }
      if (hidden) {
        param = '{ $param.hidden }
      }
      param
    }
  }

  private case class RequestBodyBuilder(
    schema: SchemaBuilder[?],
    description: Option[Expr[String]] = None,
    required: Boolean = false,
  )(using Quotes) {
    def build: Expr[RequestBody] = {
      import schema.given
      var body: Expr[RequestBody] = '{ RequestBody(Media.json(using ${schema.build})) }
      description.foreach { value =>
        body = '{ $body.description($value) }
      }
      if (required) {
        body = '{ $body.required }
      }
      body
    }
  }

  private case class ResponseBuilder(
    status: Int,
    schema: Option[SchemaBuilder[?]] = None,
    description: Option[Expr[String]] = None,
    headers: List[ResponseHeaderBuilder[?]] = Nil,
  )(using Quotes) {
    def build: Expr[Response] = {
      var response: Expr[Response] = status match {
        case 0 => '{ Response.default }
        case code => '{ Response(${Expr(code)}) }
      }
      schema.foreach { schema =>
        import schema.given
        response = '{ $response.content(Media.json(using ${schema.build})) }
      }
      description.foreach { value =>
        response = '{ $response.description($value) }
      }
      headers.foreach { header =>
        response = '{ $response.header(${header.build}) }
      }
      response
    }
  }

  private case class ResponseHeaderBuilder[T](
    name: Expr[String],
    responseType: SchemaBuilder[T],
    description: Option[Expr[String]] = None,
  )(using Quotes) {
    def build: Expr[Header] = {
      import responseType.given
      var param = '{ Header[T]($name)(using ${responseType.build}) }
      description.foreach { value =>
        param = '{ $param.description($value) }
      }
      param
    }
  }

  private case class SchemaBuilder[T]()(using val schemaType: Type[T], q: Quotes, rc: ReportContext) {
    def build: Expr[Schema[T]] = {
      import quotes.reflect.*
      Expr.summon[Schema[T]].getOrElse {
        ReportContext.errorAndAbort(s"No Schema instance found for ${TypeRepr.of[T].show}")
      }
    }
  }

}
