package hearth.kindlings.circederivation
package internal.compiletime

import hearth.MacroCommonsScala2
import scala.reflect.macros.blackbox

final private[circederivation] class CodecMacros(val c: blackbox.Context)
    extends MacroCommonsScala2
    with AnnotationSupport
    with LoadStandardExtensionsOnce
    with EncoderMacrosImpl
    with DecoderMacrosImpl
    with CodecMacrosImpl
