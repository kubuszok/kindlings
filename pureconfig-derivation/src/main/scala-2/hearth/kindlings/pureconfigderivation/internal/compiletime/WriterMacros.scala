package hearth.kindlings.pureconfigderivation
package internal.compiletime

import hearth.MacroCommonsScala2
import scala.reflect.macros.blackbox

final private[pureconfigderivation] class WriterMacros(val c: blackbox.Context)
    extends MacroCommonsScala2
    with AnnotationSupport
    with LoadStandardExtensionsOnce
    with WriterMacrosImpl
