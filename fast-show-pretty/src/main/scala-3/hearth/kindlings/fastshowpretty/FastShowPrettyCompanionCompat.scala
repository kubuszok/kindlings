package hearth.kindlings.fastshowpretty

import hearth.MacroAdapters
import internal.compiletime.FastShowPrettyMacros

@MacroAdapters
private[fastshowpretty] trait FastShowPrettyCompanionCompat { this: FastShowPretty.type =>

  /** Renders a value to a String with custom indentation configuration. */
  inline def render[A](inline value: A, config: RenderConfig): String =
    MacroAdapters.forward[FastShowPrettyMacros]("deriveInline")

  inline given derived[A]: FastShowPretty[A] = MacroAdapters.forward[FastShowPrettyMacros]("deriveTypeClass")
}
