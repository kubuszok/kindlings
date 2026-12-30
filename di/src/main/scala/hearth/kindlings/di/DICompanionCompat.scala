package hearth.kindlings.di

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.WiringMacrosImpl

private[di] trait DICompanionCompat {

  /** Start a [[DIPlan]] builder for `A` — Kindlings' own opinionated wiring endpoint (always recursive, always caching,
    * with customizable storage and per-type construction overrides). Finish the chain with `.build`.
    */
  def plan[A]: DIPlan[A] = new DIPlan[A]()

  /** `DI.plan[A]....build`: consume the builder chain and generate the wired `A`. */
  implicit class DIPlanBuildOps[A](private val plan: DIPlan[A]) {
    @CrossMacro
    def build: A = CrossMacroBundle[WiringMacrosImpl](_.buildPlan[A](plan))
  }

  /** Construct an `A` by wiring its primary-constructor parameters from values found in the enclosing lexical scope. */
  @CrossMacro
  def wire[A]: A = CrossMacroBundle[WiringMacrosImpl](_.wire[A])

  /** Like [[wire]], but recursively constructs any dependency not found in scope (refusing `java.*`/`scala.*` types).
    */
  @CrossMacro
  def wireRec[A]: A = CrossMacroBundle[WiringMacrosImpl](_.wireRec[A])

  /** Build a complete object graph for `A` from an explicit list of dependencies (instances and factory functions),
    * constructing everything else and sharing each instance through a generated local `val`.
    */
  @CrossMacro
  def autowire[A](dependencies: Any*): A = CrossMacroBundle[WiringMacrosImpl](_.autowireVarArgs[A](dependencies))

  /** Capture every public, parameterless reference-typed member of `instance` into a runtime [[Wired]] registry keyed
    * by each member's declared type (macwire's `wiredInModule`).
    */
  @CrossMacro
  def wiredInModule(in: AnyRef): Wired = CrossMacroBundle[WiringMacrosImpl](_.wiredInModule(in))

  /** Collect all values of a type conforming to `A` from the enclosing scope into a `Set[A]`. */
  @CrossMacro
  def wireSet[A]: Set[A] = CrossMacroBundle[WiringMacrosImpl](_.wireSet[A])

  /** Collect all values of a type conforming to `A` from the enclosing scope into a `List[A]`, preserving order. */
  @CrossMacro
  def wireList[A]: List[A] = CrossMacroBundle[WiringMacrosImpl](_.wireList[A])

  // wireWith — resolve each parameter of a factory function from the enclosing scope, then apply it.
  @CrossMacro
  def wireWith[RES](factory: () => RES): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, RES](factory: (A) => RES): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, RES](factory: (A, B) => RES): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, RES](factory: (A, B, C) => RES): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, RES](factory: (A, B, C, D) => RES): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, RES](factory: (A, B, C, D, E) => RES): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, RES](factory: (A, B, C, D, E, F) => RES): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, RES](factory: (A, B, C, D, E, F, G) => RES): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, RES](factory: (A, B, C, D, E, F, G, H) => RES): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, I, RES](factory: (A, B, C, D, E, F, G, H, I) => RES): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, I, J, RES](factory: (A, B, C, D, E, F, G, H, I, J) => RES): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, I, J, K, RES](factory: (A, B, C, D, E, F, G, H, I, J, K) => RES): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, I, J, K, L, RES](factory: (A, B, C, D, E, F, G, H, I, J, K, L) => RES): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, I, J, K, L, M, RES](
      factory: (A, B, C, D, E, F, G, H, I, J, K, L, M) => RES
  ): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, I, J, K, L, M, N, RES](
      factory: (A, B, C, D, E, F, G, H, I, J, K, L, M, N) => RES
  ): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, RES](
      factory: (A, B, C, D, E, F, G, H, I, J, K, L, M, N, O) => RES
  ): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, RES](
      factory: (A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P) => RES
  ): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, RES](
      factory: (A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q) => RES
  ): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, RES](
      factory: (A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R) => RES
  ): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, RES](
      factory: (A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S) => RES
  ): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, RES](
      factory: (A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T) => RES
  ): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, RES](
      factory: (A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U) => RES
  ): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
  @CrossMacro
  def wireWith[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V, RES](
      factory: (A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V) => RES
  ): RES =
    CrossMacroBundle[WiringMacrosImpl](_.wireWith[RES](factory))
}
