package hearth.kindlings.tapirschemaderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.SchemaMacrosImpl

private[tapirschemaderivation] trait KindlingsSchemaCompanionCompat { this: KindlingsSchema.type =>

  @CrossMacro
  implicit def derived[A]: KindlingsSchema[A] = CrossMacroBundle[SchemaMacrosImpl](_.deriveKindlingsSchema[A])

  @CrossMacro
  def derivedEnumeration[A]: KindlingsSchema[A] =
    CrossMacroBundle[SchemaMacrosImpl](_.deriveKindlingsSchemaEnumeration[A])
}
