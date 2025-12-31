package com.github.dwickern.apispec

import sttp.apispec.AnySchema

object play_openapi_3_0_3 extends SttpOpenAPI3_0_3PlayEncoders {
  override def anyObjectEncoding: AnySchema.Encoding = AnySchema.Encoding.Boolean
}

object play extends SttpOpenAPIPlayEncoders {
  override def anyObjectEncoding: AnySchema.Encoding = AnySchema.Encoding.Boolean
}

trait SttpOpenAPI3_0_3PlayEncoders extends internal.InternalSttpOpenAPIPlayEncoders {
  override def openApi30: Boolean = true
}

trait SttpOpenAPIPlayEncoders extends internal.InternalSttpOpenAPIPlayEncoders {
  override def openApi30: Boolean = false
  override def anyObjectEncoding: AnySchema.Encoding = AnySchema.Encoding.Boolean
}
