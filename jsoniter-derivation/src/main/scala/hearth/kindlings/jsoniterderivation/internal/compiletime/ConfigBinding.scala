package hearth.kindlings.jsoniterderivation
package internal.compiletime

import hearth.MacroCommons

/** How the config argument reaches the generated code, which differs between Scala 2 and Scala 3. */
trait ConfigBinding { this: MacroCommons =>

  def withConfigBound[Out](config: Expr[JsoniterConfig])(derive: Expr[JsoniterConfig] => Expr[Out]): Expr[Out]

  def withConfigAndArgBound[V, Out](config: Expr[JsoniterConfig], arg: Expr[V])(
      derive: (Expr[V], Expr[JsoniterConfig]) => Expr[Out]
  ): Expr[Out]
}
