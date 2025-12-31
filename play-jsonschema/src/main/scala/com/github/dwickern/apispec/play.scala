package com.github.dwickern.apispec

import com.github.dwickern.apispec.internal.JsonSchemaPlayEncoders
import sttp.apispec.AnySchema

object play extends JsonSchemaPlayEncoders {
  override def anyObjectEncoding: AnySchema.Encoding = AnySchema.Encoding.Boolean
}
