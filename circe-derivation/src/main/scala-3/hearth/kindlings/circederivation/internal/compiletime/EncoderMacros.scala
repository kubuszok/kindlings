package hearth.kindlings.circederivation
package internal.compiletime

import hearth.MacroCommonsScala3
import scala.quoted.*

final private[circederivation] class EncoderMacros(q: Quotes)
    extends MacroCommonsScala3(using q),
      AnnotationSupport,
      LoadStandardExtensionsOnce,
      SemiEvalConfigScala3,
      EncoderMacrosImpl
