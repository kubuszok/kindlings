package hearth.kindlings.tapirschemaderivation

import hearth.MacroAdapters
import internal.compiletime.SchemaMacros

import scala.language.experimental.macros

@MacroAdapters
private[tapirschemaderivation] trait KindlingsSchemaCompanionCompat { this: KindlingsSchema.type =>

  implicit def derived[A]: KindlingsSchema[A] = MacroAdapters.forward[SchemaMacros]("deriveKindlingsSchema")

  def derivedEnumeration[A]: KindlingsSchema[A] =
    MacroAdapters.forward[SchemaMacros]("deriveKindlingsSchemaEnumeration")
}
