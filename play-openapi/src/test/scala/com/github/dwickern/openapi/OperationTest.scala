package com.github.dwickern.openapi

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers.*

class OperationTest extends AnyFunSuite {

  test("update params") {
    val partial = Operation("test")
      .param[Int]
      .param[String]

    val actual = partial
      .updateParam(0, _.name("first").inPath)
      .updateParam(1, _.name("second").inQuery)

    val expected = Operation("test")
      .param(Param.path[Int]("first"))
      .param(Param.query[String]("second"))

    actual should === (expected)
  }
}
