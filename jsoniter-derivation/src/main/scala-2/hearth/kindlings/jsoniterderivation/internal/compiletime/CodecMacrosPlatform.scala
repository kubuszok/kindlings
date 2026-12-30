package hearth.kindlings.jsoniterderivation
package internal.compiletime

import hearth.MacroCommonsScala2
import hearth.std.StdExtensions

/** Scala 2 parts of the codec macros: [[withConfigBound]] works on Scala 2 trees, and `@transient` is only visible
  * through Scala 2 reflection.
  */
trait CodecMacrosPlatform extends CodecMacrosImpl with ConfigBinding {
  this: MacroCommonsScala2 & StdExtensions & AnnotationSupport =>

  override protected def hasScalaTransientField[A: Type](name: String): Boolean = {
    import c.universe.*
    Type[A].tpe.members.exists { member =>
      member.isTerm && member.name.decodedName.toString.trim == name && {
        val _ = member.info // completes the annotations
        member.annotations.exists(_.tree.tpe =:= typeOf[scala.transient])
      }
    }
  }

  /** A config bound by [[withConfigBound]] is evaluated from its original expression. (`semiEval` refuses `var`s and
    * members of the module being compiled itself.)
    */
  override protected def semiEvalConfig(configExpr: Expr[JsoniterConfig]): Option[JsoniterConfig] =
    boundConfig match {
      case Some((ident, original)) if configExpr.tree eq ident => super.semiEvalConfig(original)
      case _                                                   => super.semiEvalConfig(configExpr)
    }

  /** The config bound by [[withConfigBound]]: the reference to its parameter and the original config expression. */
  private var boundConfig: Option[(c.universe.Tree, c.Expr[JsoniterConfig])] = None

  /** A config argument which defines code (a partial-function literal, a lambda) would have its class definitions
    * duplicated by every place of the generated code that reads the config (`double definition` errors). Such a config
    * is evaluated once, as the argument of a function whose body is the generated code:
    * `((config$1: JsoniterConfig) => <generated code>).apply(<config>)`. The config argument stays where it was typed,
    * so its definitions keep their owners. The compile-time evaluation of the config still sees the original
    * expression.
    */
  override def withConfigBound[Out](config: Expr[JsoniterConfig])(
      derive: Expr[JsoniterConfig] => Expr[Out]
  ): Expr[Out] = {
    import c.universe.*
    val definesCode = config.tree.exists {
      case _: DefTree | _: Function => true
      case _                        => false
    }
    if (!definesCode) derive(config)
    else {
      val name = TermName(c.freshName("jsoniterConfig"))
      val ident = Ident(name)
      boundConfig = Some((ident, config))
      val out = derive(c.Expr[JsoniterConfig](ident))
      val param = ValDef(Modifiers(Flag.PARAM), name, TypeTree(config.actualType.widen), EmptyTree)
      c.Expr[Out](Apply(Select(Function(List(param), out.tree), TermName("apply")), List(config.tree)))
    }
  }

  /** [[withConfigBound]] for the inline entry points: when the config is bound, the value (or JSON) argument is bound
    * with it (it would otherwise move into the function's body, away from the owner it was typed with).
    */
  override def withConfigAndArgBound[V, Out](config: Expr[JsoniterConfig], arg: Expr[V])(
      derive: (Expr[V], Expr[JsoniterConfig]) => Expr[Out]
  ): Expr[Out] = {
    import c.universe.*
    var argName: Option[TermName] = None
    val out = withConfigBound(config) { cfg =>
      if (cfg eq config) derive(arg, cfg)
      else {
        val name = TermName(c.freshName("jsoniterArg"))
        argName = Some(name)
        derive(c.Expr[V](Ident(name)), cfg)
      }
    }
    argName match {
      case None       => out
      case Some(name) =>
        // ((config$1: Config) => body).apply(config)  ~>  ((config$1: Config, arg$1: V) => body).apply(config, arg)
        out.tree match {
          case Apply(Select(Function(List(cfgParam), body), apply), List(cfgArg)) =>
            val argParam = ValDef(Modifiers(Flag.PARAM), name, TypeTree(arg.actualType.widen), EmptyTree)
            c.Expr[Out](Apply(Select(Function(List(cfgParam, argParam), body), apply), List(cfgArg, arg.tree)))
          case other => c.abort(c.enclosingPosition, s"Unexpected bound config tree: $other")
        }
    }
  }
}
