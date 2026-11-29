package hearth.kindlings.derivation.compiletime

import hearth.MacroCommons

/** Scala 3 part of [[UserInstances]]. */
trait UserInstancesPlatform { this: MacroCommons =>

  /** Whether `tpe` is a proper type (not a type constructor nor a wildcard), so that it can have an instance. */
  protected def isProperType(tpe: ??): Boolean = this match {
    case scala3: hearth.MacroCommonsScala3 =>
      import scala3.quotes.reflect.*
      import tpe.Underlying as T
      UntypedType.fromTyped[T].asInstanceOf[TypeRepr].dealias match {
        case _: TypeLambda  => false
        case _: TypeBounds  => false
        case _: AppliedType => true
        case other          => other.typeSymbol.typeMembers.forall(!_.isTypeParam)
      }
    case _ => true
  }
}
