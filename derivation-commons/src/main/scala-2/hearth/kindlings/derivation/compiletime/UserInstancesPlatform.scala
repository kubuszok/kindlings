package hearth.kindlings.derivation.compiletime

import hearth.MacroCommons

/** Scala 2 part of [[UserInstances]]. */
trait UserInstancesPlatform { this: MacroCommons =>

  /** Whether `tpe` is a proper type (not a type constructor), so that it can have a type class instance. */
  protected def isProperType(tpe: ??): Boolean = {
    import tpe.Underlying as T
    !UntypedType.fromTyped[T].asInstanceOf[scala.reflect.api.Universe#Type].takesTypeArgs
  }
}
