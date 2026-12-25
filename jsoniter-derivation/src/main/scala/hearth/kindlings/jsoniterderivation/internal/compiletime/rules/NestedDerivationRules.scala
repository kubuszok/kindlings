package hearth.kindlings.jsoniterderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.jsoniterderivation.JsoniterConfig

trait NestedDerivationRulesImpl {
  this: CodecMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  /** The leaves of the sealed types derived by this expansion: still derived when `deriveNestedClasses` is off. */
  private val derivedAdtCases = scala.collection.mutable.ListBuffer.empty[??]

  // The type of the expansion (the first one that reaches the rule): not every entry point passes it as `derivedType`.
  private var nestedDerivationRoot: Option[??] = None

  private[compiletime] def registerDerivedAdtCases(leaves: List[??]): Unit = derivedAdtCases ++= leaves

  /** As jsoniter-scala with `deriveNestedClasses` off: a nested class, object, sealed type, enum or value class needs
    * an implicit codec. The derived type itself (and its recursive references), the cases of a derived sealed type,
    * `Option`s, collections, tuples, named tuples and opaque types are still derived. Only for configs known at compile
    * time.
    */
  private def nestedDerivationRefusal[A: Type](
      derivedType: Option[??],
      evaluatedConfig: Option[JsoniterConfig]
  ): Option[CodecDerivationError] =
    if (!evaluatedConfig.exists(c => !c.deriveNestedClasses)) None
    else if (nestedDerivationRoot.isEmpty) {
      nestedDerivationRoot = Some(Type[A].as_??)
      None
    } else if ((derivedType.toList ++ nestedDerivationRoot ++ derivedAdtCases).exists(isSameType[A](_))) None
    else if (!isNestedClass[A]) None
    else Some(CodecDerivationError.NestedDerivationDisabled(Type[A].prettyPrint))

  /** As jsoniter-scala with `deriveNestedClasses` off and a discriminator: the leaves of a derived sealed type are
    * derived, their implicit codecs are not used.
    */
  private[compiletime] def ignoresLeafCodecs(evaluatedConfig: Option[JsoniterConfig]): Boolean =
    evaluatedConfig.exists(c => !c.deriveNestedClasses && c.discriminatorFieldName.isDefined)

  private def isSameType[A: Type](other: ??): Boolean = {
    import other.Underlying as Other
    Type[A] =:= Type[Other]
  }

  @scala.annotation.nowarn("msg=is never used")
  private def isNestedClass[A: Type]: Boolean = {
    val tpe = Type[A]
    if (tpe.isTuple || tpe.isNamedTuple || tpe.isOpaqueType) false
    else if (IsOption.unapply(tpe).isDefined || IsCollection.unapply(tpe).isDefined) false
    else if (tpe.isEnumeration || isJavaEnumType[A] || tpe.isSealed || tpe.isCase || tpe.isCaseObject) true
    else tpe.isClass && !tpe.isAbstract && !tpe.isPrimitive && !tpe.isJvmBuiltIn
  }

  private def refuse[A: Type, B](
      derivedType: Option[??],
      evaluatedConfig: Option[JsoniterConfig]
  ): MIO[Rule.Applicability[B]] =
    nestedDerivationRefusal[A](derivedType, evaluatedConfig) match {
      case Some(error) => Log.error(error.message) >> MIO.fail(error)
      case None        => MIO.pure(Rule.yielded(s"${Type[A].prettyPrint} may be derived"))
    }

  object EncoderNestedDerivationRule extends EncoderDerivationRule("derivation of nested classes") {
    def apply[A: EncoderCtx]: MIO[Rule.Applicability[Expr[Unit]]] =
      refuse[A, Expr[Unit]](ectx.derivedType, ectx.evaluatedConfig)
  }

  object DecoderNestedDerivationRule extends DecoderDerivationRule("derivation of nested classes") {
    def apply[A: DecoderCtx]: MIO[Rule.Applicability[Expr[A]]] =
      refuse[A, Expr[A]](dctx.derivedType, dctx.evaluatedConfig)
  }
}
