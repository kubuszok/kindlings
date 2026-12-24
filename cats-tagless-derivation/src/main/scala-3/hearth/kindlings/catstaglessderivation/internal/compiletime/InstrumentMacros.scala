package hearth.kindlings.catstaglessderivation
package internal.compiletime

import hearth.MacroCommonsScala3
import scala.quoted.*

final private[catstaglessderivation] class InstrumentMacros(q: Quotes)
    extends MacroCommonsScala3(using q),
      InstrumentMacrosImpl
