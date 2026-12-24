package hearth.kindlings.catstaglessderivation
package internal.compiletime

import hearth.MacroCommonsScala3
import scala.quoted.*

final private[catstaglessderivation] class ContravariantKMacros(q: Quotes)
    extends MacroCommonsScala3(using q),
      ContravariantKMacrosImpl
