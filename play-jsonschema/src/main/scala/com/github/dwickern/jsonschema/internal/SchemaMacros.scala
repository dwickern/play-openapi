package com.github.dwickern.jsonschema.internal

import com.github.dwickern.internal.AnnotationMacros.{*, given}
import com.github.dwickern.internal.ReportContext
import com.github.dwickern.jsonschema.Schema
import com.github.dwickern.jsonschema.Schema.ObjectSchema
import play.api.libs.json.Writes

import scala.quoted.*
import scala.reflect.ClassTag

private[jsonschema] object SchemaMacros {

  def derivedMacro[T: Type](using Quotes): Expr[ObjectSchema[T]] = {
    import quotes.reflect.*

    val tpe = TypeRepr.of[T]
    val typeSymbol = tpe.typeSymbol

    if (!typeSymbol.flags.is(Flags.Case)) {
      report.errorAndAbort(s"Schema can only be derived for case classes, but ${tpe.show} is not a case class")
    }

    val properties = deriveProperties(typeSymbol)

    val baseSchema: Expr[Schema.ObjectSchema[T]] = '{ Schema.ObjectSchema[T] }
    val modifiers =
      schemaAnnotations[T](typeSymbol) ++
      systemAnnotations[T](typeSymbol) ++
      apiModelAnnotation[T](typeSymbol)

    var schema = modifiers(baseSchema).asExprOf[ObjectSchema[T]]
    properties.filterNot(_.hidden).foreach { case Property(name, propSchema, required, _) =>
      schema = '{ $schema.property(${Expr(name)}, $propSchema, ${Expr(required)}) }
    }
    schema
  }

  private case class Property(name: String, schema: Expr[Schema[?]], required: Boolean, hidden: Boolean)

  private def deriveProperties[T: Type](using Quotes)(symbol: quotes.reflect.Symbol): List[Property] = {
    import quotes.reflect.*

    val tpe = TypeRepr.of[T]

    val fields = symbol.caseFields
    val params = symbol.primaryConstructor.paramSymss.flatten
    if (fields.lengthCompare(params) != 0) {
      report.errorAndAbort(s"Expected matching field and parameter counts in ${tpe.show}")
    }

    fields.zip(params).zipWithIndex.map { case ((field, param), idx) =>
      if (field.name != param.name) {
        report.errorAndAbort(s"Expected field name \"${field.name}\" to match parameter name \"${param.name}\" in ${tpe.show}")
      }
      val name = param.name
      val paramType = tpe.memberType(param)
      val defaultMethodName = "$lessinit$greater$default$" + (idx + 1)
      val default = symbol.companionClass.declaredMethod(defaultMethodName).headOption

      paramType.asType match {
        case '[Option[pt]] => deriveProperty[pt](field, param, default, optional = true)
        case '[pt] => deriveProperty[pt](field, param, default, optional = false)
      }
    }
  }

  private def deriveProperty[T: Type](using Quotes)(
    field: quotes.reflect.Symbol,
    param: quotes.reflect.Symbol,
    defaultMethod: Option[quotes.reflect.Symbol],
    optional: Boolean,
  ): Property = {
    import quotes.reflect.*
    given ReportContext = param.pos.orElse(field.pos).map(ReportContext.fromPos).getOrElse(ReportContext.default)

    val name = param.name
    val modifiers =
      schemaAnnotations[T](param) ++
      systemAnnotations[T](field) ++
      systemAnnotations[T](param) ++
      apiModelPropertyAnnotation[T](param) ++
      jacksonAnnotations[T](param) ++
      jaxbAnnotations[T](param) ++
      Modifiers(nullable = optional || defaultMethod.nonEmpty)

    val baseSchema = summonSchema[T]
    val schema = modifiers(baseSchema)
    Property(name, schema, required = !modifiers.nullable, hidden = modifiers.hidden)
  }

  private case class Modifiers[T: Type](
    title: Option[Expr[String]] = None,
    description: Option[Expr[String]] = None,
    format: Option[Expr[String]] = None,
    examples: List[Expr[T]] = Nil,
    encodedExamples: List[Expr[Any]] = Nil,
    default: Option[Expr[T]] = None,
    encodedDefault: Option[Expr[Any]] = None,
    deprecated: Boolean = false,
    readOnly: Boolean = false,
    writeOnly: Boolean = false,
    nullable: Boolean = false,
    hidden: Boolean = false,
  )(using Quotes) {
    infix def ++ (other: Modifiers[T]): Modifiers[T] = Modifiers(
      title = title.orElse(other.title),
      description = description.orElse(other.description),
      format = format.orElse(other.format),
      examples = examples ++ other.examples,
      encodedExamples = encodedExamples ++ other.encodedExamples,
      default = default.orElse(other.default),
      encodedDefault = encodedDefault.orElse(other.encodedDefault),
      deprecated = deprecated || other.deprecated,
      readOnly = readOnly || other.readOnly,
      writeOnly = writeOnly || other.writeOnly,
      nullable = nullable || other.nullable,
      hidden = hidden || other.hidden,
    )

    def apply(expr: Expr[Schema[T]]): Expr[Schema[T]] = {
      var schema = expr
      title.foreach { value =>
        schema = '{ $schema.title(${ value }) }
      }
      description.foreach { value =>
        schema = '{ $schema.description(${ value }) }
      }
      format.foreach { value =>
        schema = '{ $schema.format(${ value }) }
      }
      examples.foreach { value =>
        given ReportContext = ReportContext.fromExpr(value)
        val writes = summonWrites[T]
        schema = '{ $schema.example(${ value })(using $writes) }
      }
      encodedExamples.foreach { value =>
        schema = '{ $schema.encodedExample(${ value }) }
      }
      default.foreach { value =>
        given ReportContext = ReportContext.fromExpr(value)
        val writes = summonWrites[T]
        schema = '{ $schema.default(${ value })(using $writes) }
      }
      encodedDefault.foreach { value =>
        schema = '{ $schema.encodedDefault(${ value }) }
      }
      if (deprecated) {
        schema = '{ $schema.deprecated }
      }
      if (readOnly) {
        schema = '{ $schema.readOnly }
      }
      if (writeOnly) {
        schema = '{ $schema.writeOnly }
      }
      if (nullable) {
        schema = '{ $schema.nullable }
      }
      schema
    }
  }

  private def summonSchema[T: Type](using Quotes, ReportContext) = {
    import quotes.reflect.*
    Expr.summon[Schema[T]].getOrElse {
      ReportContext.errorAndAbort(s"No Schema instance found for ${TypeRepr.of[T].show}")
    }
  }

  private def summonWrites[T: Type](using Quotes, ReportContext) = {
    import quotes.reflect.*
    Expr.summon[Writes[T]].getOrElse {
      ReportContext.errorAndAbort(s"No Writes instance found for ${TypeRepr.of[T].show}")
    }
  }

  private def schemaAnnotations[T: Type](using Quotes)(symbol: quotes.reflect.Symbol): Modifiers[T] = {
    Modifiers(
      title = symbol.annot[Schema.annotations.title].flatMap(_.exprFor(_.value)),
      description = symbol.annot[Schema.annotations.description].flatMap(_.exprFor(_.value)),
      examples = symbol.annots[Schema.annotations.example].flatMap(_.exprFor(_.value)).map(_.asExprOf[T]),
      encodedExamples = symbol.annots[Schema.annotations.encodedExample].flatMap(_.exprFor(_.value)),
      default = symbol.annot[Schema.annotations.default].flatMap(_.exprFor(_.value)).map(_.asExprOf[T]),
      encodedDefault = symbol.annot[Schema.annotations.encodedDefault].flatMap(_.exprFor(_.value)),
      format = symbol.annot[Schema.annotations.format].flatMap(_.exprFor(_.value)),
      deprecated = symbol.annot[Schema.annotations.deprecated].nonEmpty,
      readOnly = symbol.annot[Schema.annotations.readOnly].nonEmpty,
      writeOnly = symbol.annot[Schema.annotations.writeOnly].nonEmpty,
      hidden = symbol.annot[Schema.annotations.hidden].nonEmpty,
    )
  }

  private def systemAnnotations[T: Type](using Quotes)(symbol: quotes.reflect.Symbol): Modifiers[T] = {
    Modifiers(
      deprecated =
        symbol.annot[scala.deprecated].nonEmpty ||
          symbol.annot[java.lang.Deprecated].nonEmpty,
    )
  }

  private def jacksonAnnotations[T: Type](using Quotes)(symbol: quotes.reflect.Symbol): Modifiers[T] = {
    import com.fasterxml.jackson.annotation.*

    val jsonProperty = symbol.annot[JsonProperty]
    val access = jsonProperty.flatMap(_.exprFor(_.access)).flatMap(_.value)
    Modifiers(
      encodedDefault = jsonProperty.flatMap(_.exprFor(_.defaultValue)),
      readOnly = access.contains(JsonProperty.Access.READ_ONLY),
      writeOnly = access.contains(JsonProperty.Access.WRITE_ONLY),
      hidden = symbol.annot[JsonIgnore].exists(!_.exprFor(_.value).flatMap(_.value).contains(false)),
    )
  }

  private def jaxbAnnotations[T: Type](using Quotes)(symbol: quotes.reflect.Symbol): Modifiers[T] = {
    Modifiers(
      encodedDefault =
        symbol.annot[jakarta.xml.bind.annotation.XmlElement].flatMap(_.exprFor(_.defaultValue))
          .orElse(symbol.annot[javax.xml.bind.annotation.XmlElement].flatMap(_.exprFor(_.defaultValue))),
    )
  }

  private def apiModelAnnotation[T: Type](using Quotes)(symbol: quotes.reflect.Symbol): Modifiers[T] = {
    symbol.annot[io.swagger.annotations.ApiModel].fold(Modifiers()) { apiModel =>
      apiModel.notImplemented(_.parent)
      apiModel.notImplemented(_.discriminator)
      apiModel.notImplemented(_.subTypes)
      apiModel.notImplemented(_.reference)
      Modifiers(
        title = apiModel.exprFor(_.value),
        description = apiModel.exprFor(_.description),
      )
    }
  }

  private def apiModelPropertyAnnotation[T: Type](using Quotes)(symbol: quotes.reflect.Symbol): Modifiers[T] = {
    import io.swagger.annotations.ApiModelProperty
    import quotes.reflect.*

    symbol.annot[ApiModelProperty].fold(Modifiers()) { apiModelProperty =>
      apiModelProperty.notImplemented(_.name)
      apiModelProperty.notImplemented(_.allowableValues)
      apiModelProperty.notImplemented(_.access)
      apiModelProperty.notImplemented(_.notes)
      apiModelProperty.notImplemented(_.dataType)
      apiModelProperty.notImplemented(_.position)
      apiModelProperty.notImplemented(_.reference)
      apiModelProperty.notImplemented(_.allowEmptyValue)
      apiModelProperty.notImplemented(_.extensions)
      Modifiers(
        description = apiModelProperty.exprFor(_.value),
        encodedExamples = apiModelProperty.exprFor(_.example).toList,
        readOnly =
          apiModelProperty.exprFor(_.accessMode).flatMap(_.value).contains(ApiModelProperty.AccessMode.READ_ONLY) ||
            apiModelProperty.exprFor(_.readOnly).flatMap(_.value).contains(true),
        hidden = apiModelProperty.exprFor(_.hidden).flatMap(_.value).contains(true),
      )
    }
  }
}
