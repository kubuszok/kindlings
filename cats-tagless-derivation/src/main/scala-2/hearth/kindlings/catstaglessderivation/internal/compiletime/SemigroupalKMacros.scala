package hearth.kindlings.catstaglessderivation
package internal.compiletime

import hearth.MacroCommonsScala2
import scala.reflect.macros.blackbox

final private[catstaglessderivation] class SemigroupalKMacros(val c: blackbox.Context)
    extends MacroCommonsScala2
    with SemigroupalKMacrosImpl
