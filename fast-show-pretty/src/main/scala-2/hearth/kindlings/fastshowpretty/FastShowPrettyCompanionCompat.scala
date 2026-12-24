package hearth.kindlings.fastshowpretty

import hearth.MacroAdapters
import internal.compiletime.FastShowPrettyMacros

import scala.language.experimental.macros

@MacroAdapters
private[fastshowpretty] trait FastShowPrettyCompanionCompat { this: FastShowPretty.type =>

  /** Renders a value to a String with custom indentation configuration. */
  def render[A](value: A, config: RenderConfig): String = MacroAdapters.forward[FastShowPrettyMacros]("deriveInline")

  implicit def derived[A]: FastShowPretty[A] = MacroAdapters.forward[FastShowPrettyMacros]("deriveTypeClass")
}
