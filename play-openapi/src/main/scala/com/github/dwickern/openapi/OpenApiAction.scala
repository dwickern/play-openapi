package com.github.dwickern.openapi

import play.api.mvc.EssentialAction

import scala.EmptyTuple

trait OpenApiAction {
  def spec: Operation[?]
}

trait OpenApiAction0 extends OpenApiAction with (() => EssentialAction)
trait OpenApiAction1[P1] extends OpenApiAction with (P1 => EssentialAction)
trait OpenApiAction2[P1, P2] extends OpenApiAction with ((P1, P2) => EssentialAction)

// TODO: other arity

object OpenApiAction {
  def apply[T <: EmptyTuple](operation: Operation[T])(f: () => EssentialAction): OpenApiAction0 =
    new OpenApiAction0 {
      def spec: Operation[?] = operation
      def apply(): EssentialAction = f()
    }

  def apply[T <: P1 *: EmptyTuple, P1](operation: Operation[T])(f: P1 => EssentialAction): OpenApiAction1[P1] =
    new OpenApiAction1 {
      def spec: Operation[?] = operation
      def apply(p1: P1): EssentialAction = f(p1)
    }

  def apply[T <: P1 *: P2 *: EmptyTuple, P1, P2](operation: Operation[T])(f: (P1, P2) => EssentialAction): OpenApiAction2[P1, P2] =
    new OpenApiAction2 {
      def spec: Operation[?] = operation
      def apply(p1: P1, p2: P2): EssentialAction = f(p1, p2)
    }
}
