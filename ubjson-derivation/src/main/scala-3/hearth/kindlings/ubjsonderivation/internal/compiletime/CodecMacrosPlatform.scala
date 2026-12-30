package hearth.kindlings.ubjsonderivation
package internal.compiletime

import hearth.MacroCommonsScala3
import hearth.std.StdExtensions

/** On Scala 3 the generated code is not duplicated untyped, so a config defining code needs no binding. */
trait CodecMacrosPlatform extends CodecMacrosImpl with ConfigBinding {
  this: MacroCommonsScala3 & StdExtensions & AnnotationSupport =>

  override def withConfigBound[Out](config: Expr[UBJsonConfig])(derive: Expr[UBJsonConfig] => Expr[Out]): Expr[Out] =
    derive(config)
}
