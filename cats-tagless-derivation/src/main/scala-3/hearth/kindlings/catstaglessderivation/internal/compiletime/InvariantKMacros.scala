package hearth.kindlings.catstaglessderivation
package internal.compiletime

import hearth.MacroCommonsScala3
import scala.quoted.*

final private[catstaglessderivation] class InvariantKMacros(q: Quotes)
    extends MacroCommonsScala3(using q),
      InvariantKMacrosImpl
