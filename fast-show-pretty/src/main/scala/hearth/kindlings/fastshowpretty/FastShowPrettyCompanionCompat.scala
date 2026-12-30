package hearth.kindlings.fastshowpretty

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.FastShowPrettyMacrosImpl

private[fastshowpretty] trait FastShowPrettyCompanionCompat { this: FastShowPretty.type =>

  /** Renders a value to a String with custom indentation configuration. */
  @CrossMacro
  def render[A](value: A, config: RenderConfig): String =
    CrossMacroBundle[FastShowPrettyMacrosImpl](_.deriveInline[A](value, config))

  @CrossMacro
  implicit def derived[A]: FastShowPretty[A] = CrossMacroBundle[FastShowPrettyMacrosImpl](_.deriveTypeClass[A])
}
