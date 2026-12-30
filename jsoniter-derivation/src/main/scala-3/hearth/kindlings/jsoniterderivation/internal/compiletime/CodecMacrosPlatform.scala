package hearth.kindlings.jsoniterderivation
package internal.compiletime

import hearth.MacroCommonsScala3
import hearth.std.StdExtensions

/** On Scala 3 the generated code is not duplicated untyped, so a config defining code needs no binding. */
trait CodecMacrosPlatform extends CodecMacrosImpl with ConfigBinding {
  this: MacroCommonsScala3 & StdExtensions & AnnotationSupport =>

  override def withConfigBound[Out](config: Expr[JsoniterConfig])(
      derive: Expr[JsoniterConfig] => Expr[Out]
  ): Expr[Out] = derive(config)

  override def withConfigAndArgBound[V, Out](config: Expr[JsoniterConfig], arg: Expr[V])(
      derive: (Expr[V], Expr[JsoniterConfig]) => Expr[Out]
  ): Expr[Out] = derive(arg, config)
}
