package com.github.dwickern.internal

import scala.quoted.*

/**
 * Improves error and warning messages produced during macro expansion.
 * This type carries the context of the source code which produced the error or warning.
 *
 * For example, an error without context:
 * ```
 * [error] 394 |    given actual: ObjectSchema[User] = Schema.derived
 * [error]     |                                       ^^^^^^^^^^^^^^
 * [error]     |                                     No Writes instance found for User
 * ```
 *
 * With context:
 * ```
 * [error] 394 |    given actual: ObjectSchema[User] = Schema.derived
 * [error]     |                                       ^^^^^^^^^^^^^^
 * [error]     |                                     No Writes instance found for User
 * [error]     |---------------------------------------------------------------------------
 * [error]     |Inline stack trace
 * [error]     |- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
 * [error]     |This location contains code that was inlined from SchemaTest.scala:371
 * [error] 371 |    @example(User(id = 1, name = "John Smith", email = Some("jsmith@example.com")))
 * [error]     |             ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
 * [error]      ---------------------------------------------------------------------------
 * ```
 */
private[dwickern] sealed trait ReportContext {
  def info(msg: String): Unit
  def warning(msg: String): Unit
  def error(msg: String): Unit
  def errorAndAbort(msg: String): Nothing
}

private[dwickern] object ReportContext {
  def info(msg: String)(using ctx: ReportContext): Unit = ctx.info(msg)
  def warning(msg: String)(using ctx: ReportContext): Unit = ctx.warning(msg)
  def error(msg: String)(using ctx: ReportContext): Unit = ctx.error(msg)
  def errorAndAbort(msg: String)(using ctx: ReportContext): Nothing = ctx.errorAndAbort(msg)

  def default(using Quotes): ReportContext = new ReportContext {
    import quotes.reflect.report
    def info(msg: String): Unit = report.info(msg)
    def warning(msg: String): Unit = report.warning(msg)
    def error(msg: String): Unit = report.error(msg)
    def errorAndAbort(msg: String): Nothing = report.errorAndAbort(msg)
  }
  def fromExpr(using Quotes)(expr: Expr[Any]): ReportContext = new ReportContext {
    import quotes.reflect.report
    def info(msg: String): Unit = report.info(msg, expr)
    def warning(msg: String): Unit = report.warning(msg, expr)
    def error(msg: String): Unit = report.error(msg, expr)
    def errorAndAbort(msg: String): Nothing = report.errorAndAbort(msg, expr)
  }
  def fromPos(using Quotes)(pos: quotes.reflect.Position): ReportContext = new ReportContext {
    import quotes.reflect.report
    def info(msg: String): Unit = report.info(msg, pos)
    def warning(msg: String): Unit = report.warning(msg, pos)
    def error(msg: String): Unit = report.error(msg, pos)
    def errorAndAbort(msg: String): Nothing = report.errorAndAbort(msg, pos)
  }
}
