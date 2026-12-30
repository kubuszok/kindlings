package hearth.kindlings.dicats

import cats.effect.kernel.Resource
import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.ResourceWiringMacrosImpl

private[dicats] trait DICatsCompanionCompat {

  /** Build a `Resource[F, T]` that constructs a `T` from the supplied dependencies. F-agnostic re-imagining of
    * macwire's `autocats.autowire`. See [[hearth.kindlings.dicats.DICats]] for the full description.
    */
  @CrossMacro
  def wireResource[F[_], T](dependencies: Any*): Resource[F, T] =
    CrossMacroBundle[ResourceWiringMacrosImpl](_.wireResourceVarArgs[F, T](dependencies))
}
