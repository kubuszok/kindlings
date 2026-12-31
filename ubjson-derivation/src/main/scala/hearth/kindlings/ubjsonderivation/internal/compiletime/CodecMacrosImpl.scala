package hearth.kindlings.ubjsonderivation.internal.compiletime

import hearth.fp.DirectStyle.runSafe
import hearth.{CrossMacroBundle, MacroCommons}
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.ubjsonderivation.{UBJsonConfig, UBJsonReader, UBJsonValueCodec, UBJsonWriter}
import hearth.kindlings.ubjsonderivation.annotations.{fieldName as fieldNameAnn, named, stringified, transientField}
import hearth.kindlings.ubjsonderivation.internal.runtime.UBJsonDerivationUtils

@CrossMacroBundle
trait CodecMacrosImpl
    extends hearth.kindlings.derivation.compiletime.DerivationTimeout
    with hearth.kindlings.derivation.compiletime.NullableUnions
    with hearth.kindlings.derivation.compiletime.UserInstances
    with hearth.kindlings.derivation.compiletime.MethodFolds
    with UbjsonDerivationPolicy
    with ProductTypes
    with rules.EncoderUseCachedDefWhenAvailableRuleImpl
    with rules.EncoderUseImplicitWhenAvailableRuleImpl
    with rules.EncoderHandleAsBuiltInRuleImpl
    with rules.EncoderHandleAsValueTypeRuleImpl
    with rules.EncoderHandleAsOptionRuleImpl
    with rules.EncoderHandleAsMapRuleImpl
    with rules.EncoderHandleAsCollectionRuleImpl
    with rules.EncoderHandleAsTupleRuleImpl
    with rules.EncoderHandleAsSingletonRuleImpl
    with rules.EncoderHandleAsCaseClassRuleImpl
    with rules.EncoderHandleAsEnumRuleImpl
    with rules.DecoderUseCachedDefWhenAvailableRuleImpl
    with rules.DecoderUseImplicitWhenAvailableRuleImpl
    with rules.DecoderHandleAsBuiltInRuleImpl
    with rules.DecoderHandleAsValueTypeRuleImpl
    with rules.DecoderHandleAsOptionRuleImpl
    with rules.DecoderHandleAsMapRuleImpl
    with rules.DecoderHandleAsCollectionRuleImpl
    with rules.DecoderHandleAsTupleRuleImpl
    with rules.DecoderHandleAsSingletonRuleImpl
    with rules.DecoderHandleAsCaseClassRuleImpl
    with rules.DecoderHandleAsEnumRuleImpl
    with rules.DecoderAbsentFieldSupport
    with rules.EncoderDerivationPolicyRuleImpl
    with rules.DecoderDerivationPolicyRuleImpl {
  this: MacroCommons & StdExtensions & AnnotationSupport & ConfigBinding & CodecMacrosPlatform =>

  // The entry point: the config is bound first, see `ConfigBinding`.
  def deriveCodecBound[A: Type](config: Expr[UBJsonConfig]): Expr[UBJsonValueCodec[A]] =
    withConfigBound(config)(deriveCodecTypeClass[A](_))

  // $COVERAGE-OFF$
  override protected def derivationPolicyTypeClassName: String = "UBJsonValueCodec"
  // $COVERAGE-ON$

  override protected def derivationSettingsNamespace: String = "ubjsonDerivation"

  /** Evaluates the config at compile time when possible; `Some` enables the optimized codegen. `semiEval` follows
    * immutable local `val`s on Scala 3 (inline-argument proxies) and refuses `var`s and members of the module being
    * compiled, as in jsoniter-derivation. Overridden on Scala 2 for the configs bound by `withConfigBound`.
    */
  protected def semiEvalConfig(configExpr: Expr[UBJsonConfig]): Option[UBJsonConfig] =
    configExpr.semiEval.toOption.filter(usableAtCompileTime)

  /** The name mappers of a config evaluated at compile time are called at compile time. `semiEval` refuses user lambdas
    * it cannot run (bodies using `match` - e.g. a `PartialFunction` name mapper -, `if`, loops, `try`, `return`,
    * assignments or local definitions), but a lambda it can run may still throw when called: such configs are runtime
    * configs.
    */
  private def usableAtCompileTime(config: UBJsonConfig): Boolean =
    scala.util.Try {
      config.fieldNameMapper("a") + config.adtLeafClassNameMapper("a.B") + config.javaEnumValueNameMapper("A")
    }.isSuccess

  // Entrypoints

  /** Derive a combined UBJsonValueCodec for type A. */
  @scala.annotation.nowarn("msg=is never used")
  def deriveCodecTypeClass[A: Type](configExpr: Expr[UBJsonConfig]): Expr[UBJsonValueCodec[A]] = {
    implicit val CodecA: Type[UBJsonValueCodec[A]] = CTypes.UBJsonValueCodec[A]
    implicit val ConfigT: Type[UBJsonConfig] = CTypes.UBJsonConfig
    implicit val UBJsonReaderT: Type[UBJsonReader] = CTypes.UBJsonReader
    implicit val UBJsonWriterT: Type[UBJsonWriter] = CTypes.UBJsonWriter
    implicit val UnitT: Type[Unit] = CTypes.Unit

    val macroName = "UBJsonValueCodec.derived"
    val evConfig = semiEvalConfig(configExpr)
    // Contradictory configs (jsoniter-scala's messages): a compile-time error for configs known then, otherwise an
    // IllegalArgumentException when the codec is created.
    evConfig.flatMap(UBJsonConfig.configError).foreach(msg => Environment.reportErrorAndAbort(s"$macroName: $msg"))
    val codec = deriveCodecFromCtxAndAdaptForEntrypoint[A, UBJsonValueCodec[A]](macroName, configExpr) {
      case (encodeFn, decodeFn, nullValueExpr) =>
        Expr.quote {
          hearth.kindlings.ubjsonderivation.internal.runtime.UBJsonDerivationFactories.codecInstance[A](
            Expr.splice(nullValueExpr),
            (reader: UBJsonReader) => Expr.splice(decodeFn(Expr.quote(reader), configExpr)),
            (writer: UBJsonWriter, value: A) => Expr.splice(encodeFn(Expr.quote(value), Expr.quote(writer), configExpr))
          )
        }
    }
    if (evConfig.isDefined) codec
    else
      Expr.quote {
        UBJsonConfig.validate(Expr.splice(configExpr))
        Expr.splice(codec)
      }
  }

  // jsoniter-scala naming of fields and ADT leaves (shared design with jsoniter-derivation's CodecMacrosImpl)

  /** Java enums, including Scala 3 enums extending `java.lang.Enum` (which Hearth's `isJavaEnum` does not report). */
  private[compiletime] def isJavaEnumType[A: Type]: Boolean =
    Type[A].isJavaEnum || Type[A] <:< Type.of[java.lang.Enum[?]]

  /** The default value of a constructor parameter. A default of a non-first parameter list may depend on the preceding
    * parameters: it is only available when `argumentValues` provides all of them (as in jsoniter-scala, which computes
    * such defaults from the decoded/encoded values).
    */
  private[compiletime] def parameterDefault(param: Parameter, argumentValues: Map[String, Expr_??]): Option[Expr_??] =
    if (!param.hasDefault) None
    else
      param.defaultValue.flatMap { method =>
        val needed = method.totalParameters.flatMap(_.keys.toList)
        if (!needed.forall(argumentValues.contains)) None
        else
          foldInstanceFree(method, "Default value")(
            onTypes = _ => Map.empty,
            onValues = _ => argumentValues.filter { case (name, _) => needed.contains(name) }
          ).toOption
      }

  /** `@transientField`, or `scala.transient` with `scalaTransientSupport` (when the config is known at compile time).
    */
  private[compiletime] def isTransientParam[A: Type](
      param: Parameter,
      evaluatedConfig: Option[UBJsonConfig]
  ): Boolean = {
    implicit val TransientFieldT: Type[transientField] = CTypes.TransientField
    hasAnnotationType[transientField](param) ||
    (evaluatedConfig.exists(_.scalaTransientSupport) && hasScalaTransient[A](param))
  }

  /** `scala.transient` on a parameter / its field. */
  private[compiletime] def hasScalaTransient[A: Type](param: Parameter): Boolean = {
    implicit val ScalaTransientT: Type[scala.transient] = CTypes.ScalaTransient
    // `scala.transient` targets fields (`@field`), so it is found on the case field rather than on the parameter.
    def onCaseField: Boolean = CaseClass.parse[A].toOption.exists { cc =>
      cc.caseFields.exists(f => f.name.trim == param.name && f.hasAnnotationOfType[scala.transient])
    } || Method.select[A].named(param.name).toList.exists(_.hasAnnotationOfType[scala.transient])
    hasAnnotationType[scala.transient](param) || onCaseField
  }

  /** A `scala.transient` (and not `@transientField`) parameter with a config known only at runtime: transient only when
    * `config.scalaTransientSupport` is on, so the generic codegen checks the flag (skip on write, default on read).
    */
  private[compiletime] def isTransientAtRuntimeOnly[A: Type](
      param: Parameter,
      evaluatedConfig: Option[UBJsonConfig]
  ): Boolean = {
    implicit val TransientFieldT: Type[transientField] = CTypes.TransientField
    evaluatedConfig.isEmpty && !hasAnnotationType[transientField](param) && hasScalaTransient[A](param)
  }

  /** The leaves of an ADT / enum (nested sealed hierarchies flattened), and as in jsoniter-scala the type itself (last,
    * so that its subtypes match first) when it is a non-abstract sealed class.
    */
  private[compiletime] def adtLeaves[A: Type](enumm: Enum[A]): List[(String, ??<:[A])] = {
    val children = leafSubtypesOf(enumm)
    if (isBaseALeaf(enumm)) children :+ (Type[A].shortName -> Type[A].as_??<:[A]) else children
  }

  private def isBaseALeaf[A: Type](enumm: Enum[A]): Boolean =
    isRemainderOf[A, A](enumCasesOf(enumm)) && ProductType.asLeaf[A].isDefined

  /** The cases for [[adtLeaves]]. */
  private[compiletime] def adtCases[A: Type](enumm: Enum[A]): Enum.Cases[A] =
    leafCasesOf(enumm).withRemainders { remainder =>
      import remainder.Underlying as Remainder
      val isLeaf =
        if (Type[Remainder] =:= Type[A]) isBaseALeaf(enumm) else CaseClass.parse[Remainder].toOption.isDefined
      if (isLeaf) Enum.RemainderPolicy.Handle else Enum.RemainderPolicy.Fail
    }

  /** A non-abstract sealed class which is a leaf because of its own instances: they are coded as a product, since the
    * codec of the class itself is the codec of the whole sealed type.
    */
  private[compiletime] def sealedClassAsLeaf[A: Type, Leaf: Type](enumm: Enum[A]): Option[ProductType[Leaf]] =
    if (isRemainderOf[A, Leaf](adtCases(enumm))) ProductType.asLeaf[Leaf] else None

  /** The key override of a field: `@fieldName`, or (as jsoniter-scala, whose only field-rename annotation it is)
    * `@named`.
    */
  private[compiletime] def fieldNameOverride(param: Parameter): Option[String] = {
    implicit val FieldNameT: Type[fieldNameAnn] = CTypes.FieldName
    implicit val NamedT: Type[named] = CTypes.Named
    getAnnotationStringArg[fieldNameAnn](param, "name").orElse(getAnnotationStringArg[named](param, "name"))
  }

  /** The `@named` override of an ADT leaf's name, if any. */
  private[compiletime] def namedAnnotationOf[Child: Type]: Option[String] = {
    implicit val NamedT: Type[named] = CTypes.Named
    getTypeAnnotationStringArg[named, Child]("name")
  }

  /** The fully-qualified name of ADT leaf `Child` of `A` passed to `adtLeafClassNameMapper`, as in jsoniter-scala
    * (`pkg.Outer.Leaf`, without `$`/`.type` suffixes and type arguments; Scala 3 enum cases as `pkg.Enum.Case`).
    */
  private[compiletime] def adtLeafFullName[A: Type, Child: Type](childName: String): String = {
    def clean(printed: String): String = {
      val noArgs = printed.indexOf('[') match {
        case -1 => printed
        case i  => printed.substring(0, i)
      }
      noArgs.stripSuffix(".type").stripSuffix("$")
    }
    val printed = clean(Type.plainPrint[Child])
    if (printed == childName || printed.endsWith("." + childName)) printed
    else clean(Type.plainPrint[A]) + "." + childName
  }

  /** The name of an enum case / ADT leaf `Child` of `A`, as in jsoniter-scala: Java enum values use
    * `javaEnumValueNameMapper`, `scala.Enumeration` values their `toString`, other leaves `@named` or
    * `adtLeafClassNameMapper` of their fully-qualified names.
    */
  @scala.annotation.nowarn("msg=is never used")
  private[compiletime] def enumLeafNameExpr[A: Type, Child: Type](
      childName: String,
      config: Expr[UBJsonConfig],
      evaluatedConfig: Option[UBJsonConfig]
  ): Expr[String] = {
    implicit val StringT: Type[String] = CTypes.String
    if (isJavaEnumType[A]) evaluatedConfig match {
      case Some(c) => Expr(c.javaEnumValueNameMapper(childName))
      case None    => Expr.quote(Expr.splice(config).javaEnumValueNameMapper(Expr.splice(Expr(childName))))
    }
    else if (Type[A].isEnumeration)
      SingletonValue.unapply(Type[Child]) match {
        case Some(sv) => Expr.quote(Expr.splice(sv.singletonExpr).toString)
        case None     => Expr(childName)
      }
    else
      namedAnnotationOf[Child] match {
        case Some(name) => Expr(name)
        case None       =>
          val fullName = adtLeafFullName[A, Child](childName)
          evaluatedConfig match {
            case Some(c) => Expr(c.adtLeafClassNameMapper(fullName))
            case None    => Expr.quote(Expr.splice(config).adtLeafClassNameMapper(Expr.splice(Expr(fullName))))
          }
      }
  }

  /** Fails derivation when keys of a case class collide (after `fieldNameMapper` / `@fieldName` / `@named`), as
    * jsoniter-scala does. Only checked when the names are known at compile time.
    */
  private[compiletime] def checkFieldNameCollisions[A: Type](names: List[String]): MIO[Unit] = {
    val collisions = names.groupBy(identity).collect { case (n, ns) if ns.size > 1 => n }.toList.sorted
    if (collisions.isEmpty) MIO.pure(())
    else {
      val err = CodecDerivationError.Collision(
        s"Duplicated key(s) defined for '${Type[A].prettyPrint}': ${collisions.mkString("'", "', '", "'")}. " +
          "Keys are derived from field names of the class that are mapped by the 'UBJsonConfig.fieldNameMapper' " +
          "function or can be overridden by '@fieldName' / '@named' annotation(s). Result keys should be unique."
      )
      Log.error(err.message) >> MIO.fail(err)
    }
  }

  /** Fails derivation when ADT leaves map to the same name, as jsoniter-scala does (compile-time names only). */
  private[compiletime] def checkDiscriminatorValueCollisions[A: Type](names: List[String]): MIO[Unit] = {
    val collisions = names.groupBy(identity).collect { case (n, ns) if ns.size > 1 => n }.toList.sorted
    if (collisions.isEmpty) MIO.pure(())
    else {
      val err = CodecDerivationError.Collision(
        s"Duplicated discriminator defined for ADT base '${Type[A].prettyPrint}': ${collisions.mkString("'", "', '", "'")}. " +
          "Values for leaf classes of ADT that are returned by the 'UBJsonConfig.adtLeafClassNameMapper' function " +
          s"(or '@named' annotations, or 'javaEnumValueNameMapper' for Java enums) should be unique. Names: ${names.mkString(", ")}"
      )
      Log.error(err.message) >> MIO.fail(err)
    }
  }

  // Handles logging, error reporting and prepending "cached" defs and vals to the result.

  def deriveCodecFromCtxAndAdaptForEntrypoint[A: Type, Out: Type](
      macroName: String,
      configExpr: Expr[UBJsonConfig]
  )(
      provideCtxAndAdapt: (
          (Expr[A], Expr[UBJsonWriter], Expr[UBJsonConfig]) => Expr[Unit],
          (Expr[UBJsonReader], Expr[UBJsonConfig]) => Expr[A],
          Expr[A]
      ) => Expr[Out]
  ): Expr[Out] = {
    if (Type[A] =:= Type.of[Nothing].asInstanceOf[Type[A]] || Type[A] =:= Type.of[Any].asInstanceOf[Type[A]])
      Environment.reportErrorAndAbort(
        s"$macroName: type parameter was inferred as ${Type[A].prettyPrint}, which is likely unintended.\n" +
          s"Provide an explicit type parameter, e.g.: $macroName[MyType](...)\n" +
          "or add a type ascription to the result variable."
      )
    Log
      .namedScope(
        s"Deriving codec for ${Type[A].prettyPrint} at: ${Environment.currentPosition.prettyPrint}"
      ) {
        implicit val ConfigT: Type[UBJsonConfig] = CTypes.UBJsonConfig
        implicit val UBJsonReaderT: Type[UBJsonReader] = CTypes.UBJsonReader
        implicit val UBJsonWriterT: Type[UBJsonWriter] = CTypes.UBJsonWriter
        implicit val UnitT: Type[Unit] = CTypes.Unit

        MIO.scope {
          val cache = ValDefsCache.mlocal
          val selfType: Option[??] = Some(Type[A].as_??)

          // semiEval: evaluate config at compile time for optimized codegen.
          val evConfig: Option[UBJsonConfig] = semiEvalConfig(configExpr)

          // Encoder
          val encMIO: MIO[(Expr[A], Expr[UBJsonWriter], Expr[UBJsonConfig]) => Expr[Unit]] = {
            val defBuilder =
              ValDefBuilder.ofDef3[A, UBJsonWriter, UBJsonConfig, Unit](s"codec_encode_${Type[A].shortName}")
            for {
              _ <- Log.info(s"Forward-declaring codec encode body for ${Type[A].prettyPrint}")
              _ <- cache.forwardDeclare("codec-encode-body", defBuilder)
              builtEnc <- defBuilder.traverse { case (_, (v, w, c)) =>
                deriveEncoderRecursively[A](using EncoderCtx.from(v, w, c, cache, selfType, evConfig))
              }
              encCache <- cache.get
              _ <- cache.set(builtEnc.buildCached(encCache, "codec-encode-body"))
              _ <- Log.info(s"Defined codec encode body for ${Type[A].prettyPrint}")
              fn <- cache.get3Ary[A, UBJsonWriter, UBJsonConfig, Unit]("codec-encode-body")
            } yield fn.get
          }

          // Decoder
          val decMIO: MIO[(Expr[UBJsonReader], Expr[UBJsonConfig]) => Expr[A]] = {
            val defBuilder =
              ValDefBuilder.ofDef2[UBJsonReader, UBJsonConfig, A](s"codec_decode_${Type[A].shortName}")
            for {
              _ <- Log.info(s"Forward-declaring codec decode body for ${Type[A].prettyPrint}")
              _ <- cache.forwardDeclare("codec-decode-body", defBuilder)
              builtDec <- defBuilder.traverse { case (_, (r, c)) =>
                deriveDecoderRecursively[A](using DecoderCtx.from(r, c, cache, selfType, evConfig, Some(configExpr)))
              }
              decCache <- cache.get
              _ <- cache.set(builtDec.buildCached(decCache, "codec-decode-body"))
              _ <- Log.info(s"Defined codec decode body for ${Type[A].prettyPrint}")
              fn <- cache.get2Ary[UBJsonReader, UBJsonConfig, A]("codec-decode-body")
            } yield fn.get
          }

          // Null value
          val nullMIO: MIO[Expr[A]] = deriveNullValue[A]

          // Combine
          val ((encFn, decFn), nullVal) = runSafe {
            for {
              _ <- Environment.loadStandardExtensions().toMIO(allowFailures = false)
              result <- encMIO.parTuple(decMIO).parTuple(nullMIO)
            } yield result
          }

          val vals = runSafe(cache.get)
          val resultExpr = provideCtxAndAdapt(encFn, decFn, nullVal)
          vals.toValDefs.use(_ => resultExpr)
        }
      }
      .flatTap { result =>
        Log.info(s"Derived final codec result: ${result.prettyPrint}")
      }
      .map(referenceDerivationOptInMarker(_))
      .runToExprOrFail(
        macroName,
        infoRendering = if (shouldWeLogCodecDerivation) RenderFrom(Log.Level.Info) else DontRender,
        errorRendering = if (shouldWeLogCodecDerivation) RenderFrom(Log.Level.Info) else DontRender,
        timeout = derivationTimeout
      ) { (errorLogs, errors) =>
        val errorsRendered =
          hearth.kindlings.derivation.compiletime.DerivationErrorRendering.renderErrors(errors.toVector)
        val hint =
          "Enable debug logging with: import hearth.kindlings.ubjsonderivation.debug.logDerivationForUBJsonValueCodec or scalac option -Xmacro-settings:ubjsonDerivation.logDerivation=true"
        if (errorLogs.nonEmpty)
          s"""Macro derivation failed with the following errors:
             |$errorsRendered
             |and the following logs:
             |${hearth.kindlings.derivation.compiletime.DerivationErrorRendering.withoutAnsiCodes(errorLogs)}
             |$hint""".stripMargin
        else
          s"""Macro derivation failed with the following errors:
             |$errorsRendered
             |$hint""".stripMargin
      }
  }

  def shouldWeLogCodecDerivation: Boolean = {
    implicit val LogDerivation: Type[UBJsonValueCodec.LogDerivation] = CTypes.CodecLogDerivation
    def logDerivationImported = Expr.summonImplicit[UBJsonValueCodec.LogDerivation].isDefined

    def logDerivationSetGlobally = (for {
      data <- Environment.typedSettings.toOption
      ubjsonDerivation <- data.get("ubjsonDerivation")
      shouldLog <- ubjsonDerivation.get("logDerivation").flatMap(_.asBoolean)
    } yield shouldLog).getOrElse(false)

    logDerivationImported || logDerivationSetGlobally
  }

  // Null value derivation

  @scala.annotation.nowarn("msg=is never used")
  def deriveNullValue[A: Type]: MIO[Expr[A]] = MIO.pure {
    if (Type[A] <:< Type.of[AnyRef] || nullableUnionUnderlying[A].isDefined) Expr.quote(null.asInstanceOf[A])
    else if (Type[A] =:= Type.of[Boolean]) Expr.quote(false.asInstanceOf[A])
    else if (Type[A] =:= Type.of[Byte]) Expr.quote(0.toByte.asInstanceOf[A])
    else if (Type[A] =:= Type.of[Short]) Expr.quote(0.toShort.asInstanceOf[A])
    else if (Type[A] =:= Type.of[Int]) Expr.quote(0.asInstanceOf[A])
    else if (Type[A] =:= Type.of[Long]) Expr.quote(0L.asInstanceOf[A])
    else if (Type[A] =:= Type.of[Float]) Expr.quote(0.0f.asInstanceOf[A])
    else if (Type[A] =:= Type.of[Double]) Expr.quote(0.0.asInstanceOf[A])
    else if (Type[A] =:= Type.of[Char]) Expr.quote('\u0000'.asInstanceOf[A])
    else Expr.quote(null.asInstanceOf[A])
  }

  // Encoder Context

  final case class EncoderCtx[A](
      tpe: Type[A],
      value: Expr[A],
      writer: Expr[UBJsonWriter],
      config: Expr[UBJsonConfig],
      cache: MLocal[ValDefsCache],
      derivedType: Option[??],
      evaluatedConfig: Option[UBJsonConfig] = None
  ) {

    def nest[B: Type](newValue: Expr[B]): EncoderCtx[B] = copy[B](
      tpe = Type[B],
      value = newValue
    )

    def nestInCache(
        newValue: Expr[A],
        newWriter: Expr[UBJsonWriter],
        newConfig: Expr[UBJsonConfig]
    ): EncoderCtx[A] = copy(
      value = newValue,
      writer = newWriter,
      config = newConfig
    )

    def getInstance[B: Type]: MIO[Option[Expr[UBJsonValueCodec[B]]]] = {
      implicit val CodecB: Type[UBJsonValueCodec[B]] = CTypes.UBJsonValueCodec[B]
      cache.get0Ary[UBJsonValueCodec[B]]("cached-codec-instance")
    }
    def setInstance[B: Type](instance: Expr[UBJsonValueCodec[B]]): MIO[Unit] = {
      implicit val CodecB: Type[UBJsonValueCodec[B]] = CTypes.UBJsonValueCodec[B]
      Log.info(s"Caching UBJsonValueCodec instance for ${Type[B].prettyPrint}") >>
        cache.buildCachedWith(
          "cached-codec-instance",
          ValDefBuilder.ofLazy[UBJsonValueCodec[B]](s"codec_${Type[B].shortName}")
        )(_ => instance)
    }

    def getHelper[B: Type]: MIO[Option[(Expr[B], Expr[UBJsonWriter], Expr[UBJsonConfig]) => Expr[Unit]]] = {
      implicit val UnitT: Type[Unit] = CTypes.Unit
      implicit val UBJsonWriterT: Type[UBJsonWriter] = CTypes.UBJsonWriter
      implicit val ConfigT: Type[UBJsonConfig] = CTypes.UBJsonConfig
      cache.get3Ary[B, UBJsonWriter, UBJsonConfig, Unit]("cached-encode-method")
    }
    def setHelper[B: Type](
        helper: (Expr[B], Expr[UBJsonWriter], Expr[UBJsonConfig]) => MIO[Expr[Unit]]
    ): MIO[Unit] = {
      implicit val UnitT: Type[Unit] = CTypes.Unit
      implicit val UBJsonWriterT: Type[UBJsonWriter] = CTypes.UBJsonWriter
      implicit val ConfigT: Type[UBJsonConfig] = CTypes.UBJsonConfig
      val defBuilder =
        ValDefBuilder.ofDef3[B, UBJsonWriter, UBJsonConfig, Unit](s"encode_${Type[B].shortName}")
      for {
        _ <- Log.info(s"Forward-declaring encode helper for ${Type[B].prettyPrint}")
        _ <- cache.forwardDeclare("cached-encode-method", defBuilder)
        builtBuilder <- defBuilder.traverse { case (_, (value, writer, config)) =>
          helper(value, writer, config)
        }
        currentCache <- cache.get
        _ <- cache.set(builtBuilder.buildCached(currentCache, "cached-encode-method"))
        _ <- Log.info(s"Defined encode helper for ${Type[B].prettyPrint}")
      } yield ()
    }

    override def toString: String =
      s"encode[${tpe.prettyPrint}](value = ${value.prettyPrint}, writer = ${writer.prettyPrint}, config = ${config.prettyPrint})"
  }
  object EncoderCtx {

    def from[A: Type](
        value: Expr[A],
        writer: Expr[UBJsonWriter],
        config: Expr[UBJsonConfig],
        cache: MLocal[ValDefsCache],
        derivedType: Option[??],
        evaluatedConfig: Option[UBJsonConfig] = None
    ): EncoderCtx[A] = EncoderCtx(
      tpe = Type[A],
      value = value,
      writer = writer,
      config = config,
      cache = cache,
      derivedType = derivedType,
      evaluatedConfig = evaluatedConfig
    )
  }

  def ectx[A](implicit A: EncoderCtx[A]): EncoderCtx[A] = A

  implicit def currentEncoderValueType[A: EncoderCtx]: Type[A] = ectx.tpe

  abstract class EncoderDerivationRule(val name: String) extends Rule {
    def apply[A: EncoderCtx]: MIO[Rule.Applicability[Expr[Unit]]]
  }

  // Encoder derivation

  def deriveEncoderRecursively[A: EncoderCtx]: MIO[Expr[Unit]] =
    // `T | Null` is not cached (`String | Null` =:= `String` would share the helper of `String`): inlined.
    if (nullableUnionUnderlying[A].isDefined) deriveEncoderViaRules[A]
    // Cache ALL other types (including built-ins, options, collections) as helper defs.
    else
      ectx.getHelper[A].flatMap {
        case Some(helperCall) =>
          Log.info(s"Using cached encoder for ${Type[A].prettyPrint}") >>
            MIO.pure(helperCall(ectx.value, ectx.writer, ectx.config))
        case None =>
          for {
            _ <- ectx.setHelper[A] { (value, writer, config) =>
              deriveEncoderViaRules[A](using ectx.nestInCache(value, writer, config))
            }
            helper <- ectx.getHelper[A]
          } yield helper.get(ectx.value, ectx.writer, ectx.config)
      }

  private[compiletime] def deriveEncoderViaRules[A: EncoderCtx]: MIO[Expr[Unit]] =
    Log
      .namedScope(s"Deriving encoder for type ${Type[A].prettyPrint}") {
        Rules(
          EncoderUseImplicitWhenAvailableRule,
          EncoderDerivationPolicyRule,
          EncoderHandleAsBuiltInRule,
          EncoderHandleAsValueTypeRule,
          EncoderHandleAsOptionRule,
          // EncoderHandleAsCollectionRule now handles maps too (single IsCollection parse + IsMapOf dispatch),
          // so the standalone EncoderHandleAsMapRule is no longer in the chain (its object is kept for
          // deriveMapEntries).
          EncoderHandleAsCollectionRule,
          EncoderHandleAsTupleRule,
          EncoderHandleAsSingletonRule,
          EncoderHandleAsCaseClassRule,
          EncoderHandleAsEnumRule
        )(_[A]).flatMap {
          case Right(result) =>
            Log.info(s"Derived encoder for ${Type[A].prettyPrint}: ${result.prettyPrint}") >>
              MIO.pure(result)
          case Left(reasons) =>
            val reasonsStrings = reasons.toListMap
              // .removed(EncoderUseCachedDefWhenAvailableRule)
              .view.map { case (rule, reasons) =>
                if (reasons.isEmpty) s"The rule ${rule.name} was not applicable"
                else
                  s" - The rule ${rule.name} was not applicable, for the following reasons: ${reasons.mkString(", ")}"
              }.toList
            val err = CodecDerivationError.UnsupportedType(Type[A].prettyPrint, reasonsStrings)
            Log.error(err.message) >> MIO.fail(err)
        }
      }

  // Decoder Context

  final case class DecoderCtx[A](
      tpe: Type[A],
      reader: Expr[UBJsonReader],
      config: Expr[UBJsonConfig],
      cache: MLocal[ValDefsCache],
      derivedType: Option[??],
      evaluatedConfig: Option[UBJsonConfig] = None,
      // The config expression of the entry point (`config` is a parameter of the cached defs): what per-instance
      // `lazy val`s of the codec (computed once, not per call) can read when the config is only known at runtime.
      rootConfig: Option[Expr[UBJsonConfig]] = None
  ) {

    /** The config for per-instance values: the entry point's config expression ([[config]] when it is not known). */
    def instanceConfig: Expr[UBJsonConfig] = rootConfig.getOrElse(config)

    def nest[B: Type](newReader: Expr[UBJsonReader]): DecoderCtx[B] = copy[B](
      tpe = Type[B],
      reader = newReader
    )

    def nestInCache(
        newReader: Expr[UBJsonReader],
        newConfig: Expr[UBJsonConfig]
    ): DecoderCtx[A] = copy(
      reader = newReader,
      config = newConfig
    )

    def getInstance[B: Type]: MIO[Option[Expr[UBJsonValueCodec[B]]]] = {
      implicit val CodecB: Type[UBJsonValueCodec[B]] = CTypes.UBJsonValueCodec[B]
      cache.get0Ary[UBJsonValueCodec[B]]("cached-codec-instance")
    }
    def setInstance[B: Type](instance: Expr[UBJsonValueCodec[B]]): MIO[Unit] = {
      implicit val CodecB: Type[UBJsonValueCodec[B]] = CTypes.UBJsonValueCodec[B]
      Log.info(s"Caching UBJsonValueCodec instance for ${Type[B].prettyPrint}") >>
        cache.buildCachedWith(
          "cached-codec-instance",
          ValDefBuilder.ofLazy[UBJsonValueCodec[B]](s"codec_${Type[B].shortName}")
        )(_ => instance)
    }

    def getHelper[B: Type]: MIO[Option[(Expr[UBJsonReader], Expr[UBJsonConfig]) => Expr[B]]] = {
      implicit val UBJsonReaderT: Type[UBJsonReader] = CTypes.UBJsonReader
      implicit val ConfigT: Type[UBJsonConfig] = CTypes.UBJsonConfig
      cache.get2Ary[UBJsonReader, UBJsonConfig, B]("cached-decode-method")
    }
    def setHelper[B: Type](
        helper: (Expr[UBJsonReader], Expr[UBJsonConfig]) => MIO[Expr[B]]
    ): MIO[Unit] = {
      implicit val UBJsonReaderT: Type[UBJsonReader] = CTypes.UBJsonReader
      implicit val ConfigT: Type[UBJsonConfig] = CTypes.UBJsonConfig
      val defBuilder =
        ValDefBuilder.ofDef2[UBJsonReader, UBJsonConfig, B](s"decode_${Type[B].shortName}")
      for {
        _ <- Log.info(s"Forward-declaring decode helper for ${Type[B].prettyPrint}")
        _ <- cache.forwardDeclare("cached-decode-method", defBuilder)
        builtBuilder <- defBuilder.traverse { case (_, (reader, config)) =>
          helper(reader, config)
        }
        currentCache <- cache.get
        _ <- cache.set(builtBuilder.buildCached(currentCache, "cached-decode-method"))
        _ <- Log.info(s"Defined decode helper for ${Type[B].prettyPrint}")
      } yield ()
    }

    override def toString: String =
      s"decode[${tpe.prettyPrint}](reader = ${reader.prettyPrint}, config = ${config.prettyPrint})"
  }
  object DecoderCtx {

    def from[A: Type](
        reader: Expr[UBJsonReader],
        config: Expr[UBJsonConfig],
        cache: MLocal[ValDefsCache],
        derivedType: Option[??],
        evaluatedConfig: Option[UBJsonConfig] = None,
        rootConfig: Option[Expr[UBJsonConfig]] = None
    ): DecoderCtx[A] = DecoderCtx(
      tpe = Type[A],
      reader = reader,
      config = config,
      cache = cache,
      derivedType = derivedType,
      evaluatedConfig = evaluatedConfig,
      rootConfig = rootConfig
    )
  }

  def dctx[A](implicit A: DecoderCtx[A]): DecoderCtx[A] = A

  implicit def currentDecoderValueType[A: DecoderCtx]: Type[A] = dctx.tpe

  abstract class DecoderDerivationRule(val name: String) extends Rule {
    def apply[A: DecoderCtx]: MIO[Rule.Applicability[Expr[A]]]
  }

  // Decoder derivation

  def deriveDecoderRecursively[A: DecoderCtx]: MIO[Expr[A]] =
    // `T | Null` is not cached (`String | Null` =:= `String` would share the helper of `String`): inlined.
    if (nullableUnionUnderlying[A].isDefined) deriveDecoderViaRules[A]
    // Cache ALL other types (including built-ins, options, collections) as helper defs.
    else
      dctx.getHelper[A].flatMap {
        case Some(helperCall) =>
          Log.info(s"Using cached decoder for ${Type[A].prettyPrint}") >>
            MIO.pure(helperCall(dctx.reader, dctx.config))
        case None =>
          for {
            _ <- dctx.setHelper[A] { (reader, config) =>
              deriveDecoderViaRules[A](using dctx.nestInCache(reader, config))
            }
            helper <- dctx.getHelper[A]
          } yield helper.get(dctx.reader, dctx.config)
      }

  private[compiletime] def deriveDecoderViaRules[A: DecoderCtx]: MIO[Expr[A]] =
    Log
      .namedScope(s"Deriving decoder for type ${Type[A].prettyPrint}") {
        Rules(
          DecoderUseImplicitWhenAvailableRule,
          DecoderDerivationPolicyRule,
          DecoderHandleAsBuiltInRule,
          DecoderHandleAsValueTypeRule,
          DecoderHandleAsOptionRule,
          // DecoderHandleAsCollectionRule now handles maps too (single IsCollection parse + IsMapOf dispatch),
          // so the standalone DecoderHandleAsMapRule is no longer in the chain (its object is kept for
          // decodeMapEntries).
          DecoderHandleAsCollectionRule,
          DecoderHandleAsTupleRule,
          DecoderHandleAsSingletonRule,
          DecoderHandleAsCaseClassRule,
          DecoderHandleAsEnumRule
        )(_[A]).flatMap {
          case Right(result) =>
            Log.info(s"Derived decoder for ${Type[A].prettyPrint}: ${result.prettyPrint}") >>
              MIO.pure(result)
          case Left(reasons) =>
            val reasonsStrings = reasons.toListMap
              // .removed(DecoderUseCachedDefWhenAvailableRule)
              .view.map { case (rule, reasons) =>
                if (reasons.isEmpty) s"The rule ${rule.name} was not applicable"
                else
                  s" - The rule ${rule.name} was not applicable, for the following reasons: ${reasons.mkString(", ")}"
              }.toList
            val err = CodecDerivationError.UnsupportedType(Type[A].prettyPrint, reasonsStrings)
            Log.error(err.message) >> MIO.fail(err)
        }
      }

  // Types

  private[compiletime] object CTypes {

    def UBJsonValueCodec: Type.Ctor1[UBJsonValueCodec] = Type.Ctor1.of[UBJsonValueCodec]
    val CodecLogDerivation: Type[hearth.kindlings.ubjsonderivation.UBJsonValueCodec.LogDerivation] =
      Type.of[hearth.kindlings.ubjsonderivation.UBJsonValueCodec.LogDerivation]
    val UBJsonConfig: Type.Lazy[UBJsonConfig] = Type.Lazy(Type.of[UBJsonConfig])
    val UBJsonReader: Type.Lazy[UBJsonReader] = Type.Lazy(Type.of[UBJsonReader])
    val UBJsonWriter: Type.Lazy[UBJsonWriter] = Type.Lazy(Type.of[UBJsonWriter])
    val String: Type.Lazy[String] = Type.Lazy(Type.of[String])
    val Unit: Type.Lazy[Unit] = Type.Lazy(Type.of[Unit])
    val Any: Type.Lazy[Any] = Type.Lazy(Type.of[Any])
    val ArrayAny: Type.Lazy[Array[Any]] = Type.Lazy(Type.of[Array[Any]])
    val ListString: Type.Lazy[List[String]] = Type.Lazy(Type.of[List[String]])
    val ArrayString: Type.Lazy[Array[String]] = Type.Lazy(Type.of[Array[String]])
    val FieldIndex: Type.Lazy[UBJsonDerivationUtils.FieldIndex] = Type.Lazy(Type.of[UBJsonDerivationUtils.FieldIndex])
    val FieldName: Type.Lazy[fieldNameAnn] = Type.Lazy(Type.of[fieldNameAnn])
    val TransientField: Type.Lazy[transientField] = Type.Lazy(Type.of[transientField])
    val Stringified: Type.Lazy[stringified] = Type.Lazy(Type.of[stringified])
    val Named: Type.Lazy[named] = Type.Lazy(Type.of[named])
    val ScalaTransient: Type.Lazy[scala.transient] = Type.Lazy(Type.of[scala.transient])
    val Int: Type.Lazy[Int] = Type.Lazy(Type.of[Int])
    val Long: Type.Lazy[Long] = Type.Lazy(Type.of[Long])
    val Double: Type.Lazy[Double] = Type.Lazy(Type.of[Double])
    val Float: Type.Lazy[Float] = Type.Lazy(Type.of[Float])
    val Short: Type.Lazy[Short] = Type.Lazy(Type.of[Short])
    val Byte: Type.Lazy[Byte] = Type.Lazy(Type.of[Byte])
    val Boolean: Type.Lazy[Boolean] = Type.Lazy(Type.of[Boolean])
    val BigDecimal: Type.Lazy[BigDecimal] = Type.Lazy(Type.of[BigDecimal])
    val BigInt: Type.Lazy[BigInt] = Type.Lazy(Type.of[BigInt])
  }
}
