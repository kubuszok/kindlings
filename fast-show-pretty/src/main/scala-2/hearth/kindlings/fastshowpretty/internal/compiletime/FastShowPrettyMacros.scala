package hearth.kindlings.fastshowpretty
package internal.compiletime

import hearth.MacroCommonsScala2
import scala.reflect.macros.blackbox

final private[fastshowpretty] class FastShowPrettyMacros(val c: blackbox.Context)
    extends MacroCommonsScala2
    with FastShowPrettyMacrosImpl
    with AnnotationSupport
