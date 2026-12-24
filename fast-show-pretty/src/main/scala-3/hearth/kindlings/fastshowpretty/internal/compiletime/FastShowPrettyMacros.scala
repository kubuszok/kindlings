package hearth.kindlings.fastshowpretty
package internal.compiletime

import hearth.MacroCommonsScala3
import scala.quoted.*

final private[fastshowpretty] class FastShowPrettyMacros(q: Quotes)
    extends MacroCommonsScala3(using q),
      FastShowPrettyMacrosImpl,
      AnnotationSupport
