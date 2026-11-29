package repro

/** Shared (cross-compiled) part: `new A { override def m[..](..)(..) = src.m[..](..)(..) }` for every abstract method,
  * built exactly like Kindlings' cats-tagless TraitAlgebraBodies.overrideBody/sourceCall: AnonymousInstance.construct
  * with OverrideBody callbacks, each forwarding its OverrideContext.parameters to the source method via Method.fold.
  */
trait ReproImpl { this: hearth.MacroCommons =>

  /** @param castToExpected
    *   false: pass the override's parameters as they are; true: cast an argument that does not conform to what Hearth
    *   expects (`p.tpe`) to that type, as Kindlings does.
    */
  def forward[A: Type](src: Expr[A], castToExpected: Boolean): Expr[A] = {
    val log = List.newBuilder[String]
    def logged = log.result().mkString("\n  ", "\n  ", "")
    val ai = AnonymousInstance.parse[A].toEither match {
      case Right(ai)    => ai
      case Left(reason) => Environment.reportErrorAndAbort(s"AnonymousInstance.parse failed: $reason")
    }
    val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
      val sm = cm.method // the source method: same type, so the same Method
      cm.method.asUntyped -> new OverrideBody {
        def apply(octx: OverrideContext): Expr_?? = {
          val args = octx.parameters
          try
            sm.fold(
              onInstance = _ => src.as_??,
              onTypes = at => at.typeParams.flatten.zip(octx.typeParameters).toMap, // forward the override's tparams
              onValues = av => {
                val byName = av.totalParameters.flatten.toList.map(_._1).zip(args).toMap
                val current = av.parameters.flatten.toList.map { case (n, p) =>
                  val expected = p.tpe
                  val arg = byName(n)
                  log += (
                    s"${sm.name}: param `$n` expects ${expected.plainPrint}, override passes ${arg.value.plainPrint}: ${arg.Underlying.plainPrint}" +
                      s" (conforms: ${arg.Underlying <:< expected.Underlying})"
                  )
                  n -> (
                    if (!castToExpected || arg.Underlying <:< expected.Underlying) arg
                    else {
                      import expected.{Underlying => E}
                      import arg.{Underlying => A0}
                      Expr.quote(Expr.splice(arg.value.asInstanceOf[Expr[A0]]).asInstanceOf[E]).as_??
                    }
                  )
                }
                byName ++ current
              }
            ) match {
              case Right(e) => e
              case Left(e)  => Environment.reportErrorAndAbort(s"Method.fold of ${sm.name} returned Left: $e$logged")
            }
          catch {
            case e: Throwable
                if !e.getClass.getName.contains("Abort") && !e.getClass.getName.contains("StopMacroExpansion") =>
              Environment.reportErrorAndAbort(s"Method.fold of ${sm.name} threw: $e$logged")
          }
        }
      }
    }.toMap
    ai.construct(None, Map.empty, overrides) match {
      case Right(expr) =>
        Environment.reportInfo(s"generated: ${expr.plainPrint}$logged")
        expr
      case Left(errors) => Environment.reportErrorAndAbort(s"construct failed: ${errors.toVector.mkString(", ")}")
    }
  }
}
