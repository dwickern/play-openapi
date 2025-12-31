package com.github.dwickern.internal

import com.github.dwickern.macros.NameOf.nameOf

import scala.quoted.*
import scala.reflect.ClassTag

private[dwickern] object AnnotationMacros {

  private type Annotation = java.lang.annotation.Annotation | scala.annotation.Annotation

  extension (using Quotes)(symbol: quotes.reflect.Symbol) {
    /**
     * Get the annotation of type `T` associated with the symbol
     */
    def annot[T <: Annotation : Type]: Option[Expr[T]] = {
      import quotes.reflect.*

      val typeSymbol = TypeRepr.of[T].typeSymbol
      symbol.getAnnotation(typeSymbol).map(_.asExprOf[T])
    }

    /**
     * Get all annotations of type `T` associated with the symbol
     */
    def annots[T <: Annotation : Type]: List[Expr[T]] = {
      import quotes.reflect.*

      val typeSymbol = TypeRepr.of[T].typeSymbol
      symbol.annotations
        .filter(_.tpe.typeSymbol == typeSymbol)
        .reverse // preserve annotation order
        .map(_.asExprOf[T])
    }
  }

  /**
   * Extract `T` from `classOf[T]`
   */
  object classOf {
    def unapply(expr: Expr[Class[?]])(using Quotes): Option[Type[?]] = {
      import quotes.reflect.*
      expr.asTerm match {
        case TypeApply(classOf, List(tpt)) if classOf.symbol == defn.Predef_classOf =>
          Some(tpt.tpe.asType)
        case _ =>
          None
      }
    }
  }

  /**
   * Extract `items` from `Array.apply[T](items*)(using ClassTag[T])`
   */
  object ArrayOf {
    def unapply[T: Type](expr: Expr[Array[T]])(using Quotes): Option[List[Expr[T]]] = {
      import quotes.reflect.*
      expr.asTerm match {
        case Apply(Apply(TypeApply(Select(Ident("Array"), "apply"), _), List(Typed(Repeated(items, _), _))), List(classTag)) =>
          Some(items.map(_.asExprOf[T]))
        case _ =>
          None
      }
    }
  }

  given [E <: java.lang.Enum[E] : ClassTag]: FromExpr[E] with {
    /**
     * Extract the literal value of a Java Enum expression
     */
    def unapply(expr: Expr[E])(using Quotes): Option[E] = {
      import quotes.reflect.*
      @scala.annotation.tailrec
      def rec(tree: Term): Option[E] = tree match {
        case NamedArg(_, term) => rec(term)
        case Select(_, name) =>
          val clazz: Class[E] = summon[ClassTag[E]].runtimeClass.asInstanceOf[Class[E]]
          Some(java.lang.Enum.valueOf(clazz, name))
        case _ => None
      }
      rec(expr.asTerm)
    }
  }

  private def paramByName[T: Type](expr: Expr[T], name: String)(using Quotes): quotes.reflect.Term = {
    import quotes.reflect.*

    val tpe = TypeRepr.of[T]
    val typeSymbol = tpe.typeSymbol

    val args = expr.asTerm match {
      case Apply(_, args) => args
      case term =>
        report.errorAndAbort(s"Expected @${tpe.show}() constructor but found: ${term.show}", term.pos)
    }
    val idx = typeSymbol.primaryConstructor.paramSymss.flatten.indexWhere(_.name == name) match {
      case -1 => report.errorAndAbort(s"Could not find member \"$name\" in @${tpe.show}() constructor", expr)
      case idx => idx
    }
    args(idx)
  }

  extension (using Quotes)(term: quotes.reflect.Term) {
    private def paramValue: Option[quotes.reflect.Term] = {
      import quotes.reflect.*
      term match {
        case Ident("_") => None
        case NamedArg(_, Ident("_")) => None
        case NamedArg(_, term) => Some(term)
        case term => Some(term)
      }
    }
  }

  extension [T <: Annotation : Type](expr: Expr[T]) {
    inline def exprFor[V: Type](inline f: T => V)(using Quotes): Option[Expr[V]] = expr.exprForName(nameOf[T](f))
    inline def notImplemented[V](inline f: T => V)(using Quotes): Unit = paramNotImplemented[T, V](expr, nameOf[T](f))

    def exprForName[V: Type](name: String)(using Quotes): Option[Expr[V]] = {
      paramByName(expr, name).paramValue.map(_.asExprOf[V])
    }
  }

  def notImplemented[T <: Annotation: Type](exprOpt: Option[Expr[T]])(using Quotes): Unit = {
    import quotes.reflect.*
    exprOpt.foreach { expr =>
      report.warning(s"Annotation is not implemented: @${TypeRepr.of[T].show}", expr)
    }
  }

  private def paramNotImplemented[T <: Annotation: Type, V](expr: Expr[T], name: String)(using Quotes): Unit = {
    import quotes.reflect.*
    val term = paramByName(expr, name)
    if (term.paramValue.nonEmpty) {
      report.warning(s"Annotation property is not implemented: @${TypeRepr.of[T].show}($name = ???)", term.pos)
    }
  }
}
