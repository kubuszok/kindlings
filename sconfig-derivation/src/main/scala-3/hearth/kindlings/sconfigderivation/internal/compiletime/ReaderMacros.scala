package hearth.kindlings.sconfigderivation
package internal.compiletime

import hearth.MacroCommonsScala3
import scala.quoted.*

final private[sconfigderivation] class ReaderMacros(q: Quotes)
    extends MacroCommonsScala3(using q),
      AnnotationSupport,
      LoadStandardExtensionsOnce,
      ReaderMacrosImpl
