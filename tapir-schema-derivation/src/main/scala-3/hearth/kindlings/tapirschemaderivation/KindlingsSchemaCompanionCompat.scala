package hearth.kindlings.tapirschemaderivation

import hearth.MacroAdapters
import internal.compiletime.SchemaMacros

@MacroAdapters
private[tapirschemaderivation] trait KindlingsSchemaCompanionCompat { this: KindlingsSchema.type =>

  inline given derived[A]: KindlingsSchema[A] = MacroAdapters.forward[SchemaMacros]("deriveKindlingsSchema")

  inline def derivedEnumeration[A]: KindlingsSchema[A] =
    MacroAdapters.forward[SchemaMacros]("deriveKindlingsSchemaEnumeration")
}
