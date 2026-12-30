package hearth.kindlings.ubjsonderivation
package internal.compiletime

import hearth.MacroCommons

/** How the config argument reaches the generated code, which differs between Scala 2 and Scala 3. */
trait ConfigBinding { this: MacroCommons =>

  def withConfigBound[Out](config: Expr[UBJsonConfig])(derive: Expr[UBJsonConfig] => Expr[Out]): Expr[Out]
}
