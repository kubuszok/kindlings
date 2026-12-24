package hearth.kindlings.pureconfigderivation
package internal.compiletime

import hearth.MacroCommonsScala3
import scala.quoted.*

final private[pureconfigderivation] class ConvertMacros(q: Quotes)
    extends MacroCommonsScala3(using q),
      AnnotationSupport,
      LoadStandardExtensionsOnce,
      ReaderMacrosImpl,
      WriterMacrosImpl,
      ConvertMacrosImpl
