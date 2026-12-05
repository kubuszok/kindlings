package hearth.kindlings.pureconfigderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.pureconfigderivation.KindlingsConfigKeyReader
import hearth.kindlings.pureconfigderivation.internal.runtime.PureConfigDerivationUtils
import hearth.kindlings.derivation.compiletime.StableChildrenOrder
import pureconfig.ConfigCursor
import pureconfig.error.ConfigReaderFailures

trait ReaderHandleAsMapRuleImpl {
  this: ReaderMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  @scala.annotation.nowarn("msg=Infinite loop")
  object ReaderHandleAsMapRule extends ReaderDerivationRule("handle as map when possible") {

    @scala.annotation.nowarn("msg=is never used")
    def apply[A: ReaderCtx]: MIO[Rule.Applicability[Expr[Either[ConfigReaderFailures, A]]]] =
      Log.info(s"Attempting to handle ${Type[A].prettyPrint} as a map") >> {
        Type[A] match {
          case IsMap(isMap) =>
            import isMap.Underlying as Pair
            decodeMapEntries[A, Pair](isMap.value)
          case _ =>
            MIO.pure(Rule.yielded(s"The type ${Type[A].prettyPrint} is not a map"))
        }
      }

    /** Whether the key is a plain `String` (used as is, the fast path): a `String` that is not a value type wrapping
      * one (an Iron / refined / neotype / opaque / `AnyVal` newtype over `String` is a subtype of `String` but still
      * read with its own key reader, so its validation runs).
      */
    private def isPlainStringKey[K: Type]: Boolean = {
      implicit val StringT: Type[String] = RTypes.String
      (Type[K] <:< Type[String]) && (Type[K] match {
        case IsValueType(_) => false
        case _              => true
      })
    }

    /** The built-in key readers of `KindlingsConfigKeyReader`'s companion: not user-provided (the macro reads these
      * types itself).
      */
    private lazy val builtInKeyReaders: Seq[UntypedMethod] =
      Type.of[KindlingsConfigKeyReader.type].unsortedMethods.collect {
        case method if method.isImplicit => method.asUntyped
      }

    /** A user-provided `KindlingsConfigKeyReader[K]` in scope (not one of the built-in ones). */
    private def userKeyReader[K: Type]: Option[Expr[KindlingsConfigKeyReader[K]]] =
      RTypes.KindlingsConfigKeyReader[K].summonExprIgnoring(builtInKeyReaders*).toOption

    // Exposed so the combined collection-or-map rule can call it after a single IsCollection parse.
    @scala.annotation.nowarn("msg=is never used")
    private[rules] def decodeMapEntries[A: ReaderCtx, Pair: Type](
        isMap: IsMapOf[A, Pair]
    ): MIO[Rule.Applicability[Expr[Either[ConfigReaderFailures, A]]]] = {
      import isMap.{Key, Value, CtorResult}
      implicit val StringT: Type[String] = RTypes.String
      implicit val ConfigCursorT: Type[ConfigCursor] = RTypes.ConfigCursor
      implicit val EitherValueT: Type[Either[ConfigReaderFailures, Value]] = RTypes.ReaderResult[Value]
      implicit val EitherA: Type[Either[ConfigReaderFailures, A]] = RTypes.ReaderResult[A]

      // `String` keys keep the fast path (the key is used as is) unless a user-provided
      // `KindlingsConfigKeyReader[String]` is in scope. Any other key type is read from the key's string with its key
      // reader — user-provided, built-in, or derived (a value type, an enum of case objects) — and its failures are
      // reported under the key (issue #416).
      val keyDecoderMIO: MIO[Option[Expr[String => Either[ConfigReaderFailures, Key]]]] =
        if (isPlainStringKey[Key] && userKeyReader[Key].isEmpty)
          MIO.pure(None)
        else
          deriveKeyReader[Key]

      keyDecoderMIO.flatMap { keyDecoderOpt =>
        if (keyDecoderOpt.isEmpty && !isPlainStringKey[Key])
          MIO.pure(
            Rule.yielded(
              s"Map key type ${Key.prettyPrint} is not String and no key reader could be derived" +
                hearth.kindlings.derivation.compiletime.ValueTypeIntegrationHints
                  .hint(ReaderHandleAsMapRuleImpl.this)(Key)
            )
          )
        else
          LambdaBuilder
            .of1[ConfigCursor]("valueCursor")
            .traverse { valueCursorExpr =>
              deriveReaderRecursively[Value](using rctx.nest[Value](valueCursorExpr))
            }
            .map { builder =>
              val decodeFn = builder.build[Either[ConfigReaderFailures, Value]]
              val factoryExpr = isMap.factory
              val buildStep = isMap.build

              val readLoop: Expr[scala.collection.mutable.Builder[Pair, CtorResult]] = keyDecoderOpt match {
                case None =>
                  Expr.quote {
                    val mapBuilder = Expr.splice(factoryExpr).newBuilder
                    val reader = PureConfigDerivationUtils.readerFromFn(Expr.splice(decodeFn))
                    val cursor = Expr.splice(rctx.cursor)
                    cursor.asMap match {
                      case Right(map) =>
                        // Every value is read and all failures are reported, as upstream's `mapObject` does.
                        val failures = new PureConfigDerivationUtils.FailureAccumulator
                        map.foreach { case (key, valueCursor) =>
                          reader.from(valueCursor) match {
                            case Right(v) =>
                              if (failures.isEmpty)
                                mapBuilder += Expr.splice(
                                  isMap.pair(Expr.quote(key.asInstanceOf[Key]), Expr.quote(v))
                                )
                            case Left(e) =>
                              failures.add(e)
                          }
                        }
                        failures.throwIfAny()
                      case Left(e) =>
                        throw new PureConfigDerivationUtils.CollectionBuildException(e)
                    }
                    mapBuilder
                  }

                case Some(keyDecoderExpr) =>
                  Expr.quote {
                    val mapBuilder = Expr.splice(factoryExpr).newBuilder
                    val reader = PureConfigDerivationUtils.readerFromFn(Expr.splice(decodeFn))
                    val keyDecode = Expr.splice(keyDecoderExpr)
                    val cursor = Expr.splice(rctx.cursor)
                    cursor.asMap match {
                      case Right(map) =>
                        // Every key and value is read and all failures are reported, as upstream's `mapObject` does;
                        // a key that its key reader cannot read fails under that key.
                        val failures = new PureConfigDerivationUtils.FailureAccumulator
                        map.foreach { case (key, valueCursor) =>
                          keyDecode(key) match {
                            case Right(k) =>
                              reader.from(valueCursor) match {
                                case Right(v) =>
                                  if (failures.isEmpty)
                                    mapBuilder += Expr.splice(isMap.pair(Expr.quote(k), Expr.quote(v)))
                                case Left(e) =>
                                  failures.add(e)
                              }
                            case Left(e) =>
                              failures.add(PureConfigDerivationUtils.keyFailuresAtCursor(valueCursor, e))
                          }
                        }
                        failures.throwIfAny()
                      case Left(e) =>
                        throw new PureConfigDerivationUtils.CollectionBuildException(e)
                    }
                    mapBuilder
                  }
              }
              val buildResultExpr = buildStep.ctor(readLoop)

              buildStep match {
                case _: CtorLikeOf.PlainValue[?, ?] =>
                  Rule.matched(Expr.quote {
                    try Right(Expr.splice(buildResultExpr.asInstanceOf[Expr[A]]))
                    catch {
                      case e: PureConfigDerivationUtils.CollectionBuildException => Left(e.error)
                    }
                  })

                case _: CtorLikeOf.EitherStringOrValue[?, ?] =>
                  val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[String, A]]]
                  Rule.matched(Expr.quote {
                    try
                      Expr.splice(eitherExpr) match {
                        case Right(value) => Right(value)
                        case Left(err)    =>
                          Left(PureConfigDerivationUtils.liftStringError(Expr.splice(rctx.cursor), err))
                      }
                    catch {
                      case e: PureConfigDerivationUtils.CollectionBuildException => Left(e.error)
                    }
                  })

                case _: CtorLikeOf.EitherIterableStringOrValue[?, ?] =>
                  val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[Iterable[String], A]]]
                  Rule.matched(Expr.quote {
                    try
                      Expr.splice(eitherExpr) match {
                        case Right(value) => Right(value)
                        case Left(errs)   =>
                          Left(
                            PureConfigDerivationUtils.liftStringError(Expr.splice(rctx.cursor), errs.mkString("\n"))
                          )
                      }
                    catch {
                      case e: PureConfigDerivationUtils.CollectionBuildException => Left(e.error)
                    }
                  })

                case _: CtorLikeOf.EitherThrowableOrValue[?, ?] =>
                  val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[Throwable, A]]]
                  Rule.matched(Expr.quote {
                    try
                      Expr.splice(eitherExpr) match {
                        case Right(value) => Right(value)
                        case Left(err)    =>
                          Left(PureConfigDerivationUtils.liftStringError(Expr.splice(rctx.cursor), err.getMessage))
                      }
                    catch {
                      case e: PureConfigDerivationUtils.CollectionBuildException => Left(e.error)
                    }
                  })

                case _: CtorLikeOf.EitherIterableThrowableOrValue[?, ?] =>
                  val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[Iterable[Throwable], A]]]
                  Rule.matched(Expr.quote {
                    try
                      Expr.splice(eitherExpr) match {
                        case Right(value) => Right(value)
                        case Left(errs)   =>
                          Left(
                            PureConfigDerivationUtils
                              .liftStringError(Expr.splice(rctx.cursor), errs.map(_.getMessage).mkString("\n"))
                          )
                      }
                    catch {
                      case e: PureConfigDerivationUtils.CollectionBuildException => Left(e.error)
                    }
                  })
              }
            }
      }
    }

    /** The decoding of a map key from its string: with its key reader — user-provided, built-in, or derived for a value
      * type (which validates the key) or an enum of case objects (by their configured names). `None` when no key reader
      * could be derived.
      */
    private def deriveKeyReader[K: Type](implicit
        ctx: ReaderCtx[?]
    ): MIO[Option[Expr[String => Either[ConfigReaderFailures, K]]]] =
      Log.info(s"Attempting to derive key reader for ${Type[K].prettyPrint}") >> {
        // 1. A user-provided KindlingsConfigKeyReader[K] takes precedence over the built-in and derived ones.
        userKeyReader[K] match {
          case Some(codec) =>
            Log.info(s"Found user-provided KindlingsConfigKeyReader[${Type[K].prettyPrint}]") >>
              cacheKeyReader(codec).map(cached => Some(keyReaderFn(cached)))
          case None =>
            // 2. A built-in key reader of the companion (String, Boolean, Char, the numeric primitives, ...).
            RTypes.KindlingsConfigKeyReader[K].summonExprIgnoring().toEither match {
              case Right(codec) =>
                Log.info(s"Found built-in KindlingsConfigKeyReader[${Type[K].prettyPrint}]") >>
                  cacheKeyReader(codec).map(cached => Some(keyReaderFn(cached)))
              case Left(_) =>
                if (Type[K].isNamedTuple) MIO.pure(None)
                else
                  Type[K] match {
                    // 3. A value type: read the key with the inner key reader, then wrap (validating) it.
                    case IsValueType(isValueType) =>
                      import isValueType.Underlying as Inner
                      deriveKeyReader[Inner].map {
                        case Some(innerFn) => Some(buildValueTypeKeyReader[K, Inner](isValueType.value, innerFn))
                        case None          => None
                      }
                    // 4. An enum of case objects: read the key by the (configured) name of the case.
                    case _ =>
                      Enum.parse[K].toOption match {
                        case Some(enumm) => deriveEnumKeyReader[K](enumm)
                        case None        => MIO.pure(None)
                      }
                  }
            }
        }
      }

    private def keyReaderFn[K: Type](
        codec: Expr[KindlingsConfigKeyReader[K]]
    ): Expr[String => Either[ConfigReaderFailures, K]] =
      Expr.quote((s: String) => Expr.splice(codec).fromKey(s))

    /** A summoned key reader as a lazy val of the derived instance: resolved once, not on every key. */
    private def cacheKeyReader[K: Type](
        codec: Expr[KindlingsConfigKeyReader[K]]
    )(implicit ctx: ReaderCtx[?]): MIO[Expr[KindlingsConfigKeyReader[K]]] = {
      implicit val KeyReaderK: Type[KindlingsConfigKeyReader[K]] = RTypes.KindlingsConfigKeyReader[K]
      val cacheKey = s"cached-key-reader:${Type[K].plainPrint}"
      for {
        state <- ctx.cache.get
        builder = ValDefBuilder.ofLazy[KindlingsConfigKeyReader[K]](s"keyReader_${Type[K].shortName}")
        _ <-
          if (builder.isBuilt(state, cacheKey)) MIO.pure(())
          else ctx.cache.buildCachedWith(cacheKey, builder)(_ => codec)
        cached <- ctx.cache.get0Ary[KindlingsConfigKeyReader[K]](cacheKey).map(_.get)
      } yield cached
    }

    /** Build a `String => Either[ConfigReaderFailures, K]` that reads the key with the inner key reader and wraps it
      * into the value type (a validating wrap's `Left` becomes a `CannotConvert` failure under the key).
      */
    private def buildValueTypeKeyReader[K: Type, Inner: Type](
        isValueType: IsValueTypeOf[K, Inner],
        innerKeyReader: Expr[String => Either[ConfigReaderFailures, Inner]]
    ): Expr[String => Either[ConfigReaderFailures, K]] =
      isValueType.wrap match {
        case _: CtorLikeOf.PlainValue[?, ?] =>
          Expr.quote { (s: String) =>
            Expr.splice(innerKeyReader).apply(s).map { (inner: Inner) =>
              Expr.splice(isValueType.wrap.apply(Expr.quote(inner)).asInstanceOf[Expr[K]])
            }
          }
        case _: CtorLikeOf.EitherStringOrValue[?, ?] =>
          Expr.quote { (s: String) =>
            Expr.splice(innerKeyReader).apply(s).flatMap { (inner: Inner) =>
              Expr
                .splice(isValueType.wrap.apply(Expr.quote(inner)).asInstanceOf[Expr[Either[String, K]]])
                .left
                .map((msg: String) => PureConfigDerivationUtils.keyCannotConvert(s, "validated type", msg))
            }
          }
        case _: CtorLikeOf.EitherIterableStringOrValue[?, ?] =>
          Expr.quote { (s: String) =>
            Expr.splice(innerKeyReader).apply(s).flatMap { (inner: Inner) =>
              Expr
                .splice(isValueType.wrap.apply(Expr.quote(inner)).asInstanceOf[Expr[Either[Iterable[String], K]]])
                .left
                .map((errs: Iterable[String]) =>
                  PureConfigDerivationUtils.keyCannotConvert(s, "validated type", errs.mkString("\n"))
                )
            }
          }
        case _: CtorLikeOf.EitherThrowableOrValue[?, ?] =>
          Expr.quote { (s: String) =>
            Expr.splice(innerKeyReader).apply(s).flatMap { (inner: Inner) =>
              Expr
                .splice(isValueType.wrap.apply(Expr.quote(inner)).asInstanceOf[Expr[Either[Throwable, K]]])
                .left
                .map((err: Throwable) =>
                  PureConfigDerivationUtils.keyCannotConvert(s, "validated type", err.getMessage)
                )
            }
          }
        case _: CtorLikeOf.EitherIterableThrowableOrValue[?, ?] =>
          Expr.quote { (s: String) =>
            Expr.splice(innerKeyReader).apply(s).flatMap { (inner: Inner) =>
              Expr
                .splice(
                  isValueType.wrap.apply(Expr.quote(inner)).asInstanceOf[Expr[Either[Iterable[Throwable], K]]]
                )
                .left
                .map((errs: Iterable[Throwable]) =>
                  PureConfigDerivationUtils.keyCannotConvert(
                    s,
                    "validated type",
                    errs.map(_.getMessage).mkString("\n")
                  )
                )
            }
          }
      }

    /** A key reader for an enum of case objects (a sealed family of case objects, a Scala 3 `enum`, a Java enum): the
      * key is the (configured) name of the case; an unknown name is a `CannotConvert` failure. The name -> case lookup
      * is a lazy val of the derived instance, built once, not on every key.
      */
    private def deriveEnumKeyReader[K: Type](
        enumm: Enum[K]
    )(implicit ctx: ReaderCtx[?]): MIO[Option[Expr[String => Either[ConfigReaderFailures, K]]]] = {
      implicit val StringT: Type[String] = RTypes.String
      implicit val FnK: Type[String => Either[ConfigReaderFailures, K]] =
        Type.of[String => Either[ConfigReaderFailures, K]]
      implicit val MapStringK: Type[Map[String, K]] = Type.of[Map[String, K]]

      val childrenList = StableChildrenOrder.directChildren(ReaderHandleAsMapRuleImpl.this)(enumm)
      val singletons: List[(String, Expr[K])] = childrenList.flatMap { case (name, child) =>
        import child.Underlying as ChildType
        SingletonValue.unapply(Type[ChildType]).map(sv => (name, sv.singletonExpr.asInstanceOf[Expr[K]]))
      }
      if (childrenList.isEmpty || singletons.size != childrenList.size) MIO.pure(None)
      else {
        def mapExpr(entries: List[(Expr[String], Expr[K])]): Expr[Map[String, K]] =
          entries.foldRight(Expr.quote(Map.empty[String, K])) { case ((k, v), acc) =>
            Expr.quote(Expr.splice(acc).updated(Expr.splice(k), Expr.splice(v)))
          }
        // the (transformed) names of the cases: constants when the config is known at compile time, otherwise
        // computed once per instance (the lookup map is a lazy val)
        val lookupMapExpr: Expr[Map[String, K]] = ctx.evaluatedConfig match {
          case Some(c) =>
            mapExpr(singletons.map { case (name, e) => (Expr(c.transformConstructorNames(name)): Expr[String], e) })
          case None =>
            Expr.quote {
              val transform = Expr.splice(ctx.instanceConfig).transformConstructorNames
              Expr.splice(
                mapExpr(singletons.map { case (name, e) => (Expr.quote(transform(Expr.splice(Expr(name)))), e) })
              )
            }
        }
        val cacheKey = s"cached-enum-key-lookup:${Type[K].plainPrint}"
        for {
          state <- ctx.cache.get
          builder = ValDefBuilder.ofLazy[Map[String, K]](s"enumKeyLookup_${Type[K].shortName}")
          _ <-
            if (builder.isBuilt(state, cacheKey)) MIO.pure(())
            else ctx.cache.buildCachedWith(cacheKey, builder)(_ => lookupMapExpr)
          lookup <- ctx.cache.get0Ary[Map[String, K]](cacheKey).map(_.get)
        } yield Some(Expr.quote { (s: String) =>
          PureConfigDerivationUtils.decodeEnumKey[K](s, Expr.splice(lookup), Expr.splice(Expr(Type[K].shortName)))
        })
      }
    }
  }
}
