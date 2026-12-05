package hearth.kindlings.sconfigderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.sconfigderivation.{ConfigDecodingError, ConfigReader}
import hearth.kindlings.sconfigderivation.internal.runtime.SConfigDerivationUtils
import org.ekrich.config.ConfigValue

trait ReaderHandleAsMapRuleImpl {
  this: ReaderMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  @scala.annotation.nowarn("msg=Infinite loop")
  object ReaderHandleAsMapRule extends ReaderDerivationRule("handle as map when possible") {

    @scala.annotation.nowarn("msg=is never used")
    def apply[A: ReaderCtx]: MIO[Rule.Applicability[Expr[Either[ConfigDecodingError, A]]]] =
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
      * one.
      */
    private def isPlainStringKey[K: Type]: Boolean = {
      implicit val StringT: Type[String] = RTypes.String
      (Type[K] <:< Type[String]) && (Type[K] match {
        case IsValueType(_) => false
        case _              => true
      })
    }

    // Exposed so the combined collection-or-map rule can call it after a single IsCollection parse.
    @scala.annotation.nowarn("msg=is never used")
    private[rules] def decodeMapEntries[A: ReaderCtx, Pair: Type](
        isMap: IsMapOf[A, Pair]
    ): MIO[Rule.Applicability[Expr[Either[ConfigDecodingError, A]]]] = {
      import isMap.{Key, Value, CtorResult}
      implicit val StringT: Type[String] = RTypes.String
      implicit val ConfigValueT: Type[ConfigValue] = RTypes.ConfigValue
      implicit val EitherValueT: Type[Either[ConfigDecodingError, Value]] = RTypes.ReaderResult[Value]
      implicit val EitherA: Type[Either[ConfigDecodingError, A]] = RTypes.ReaderResult[A]
      implicit val ReaderKeyT: Type[ConfigReader[Key]] = RTypes.ConfigReader[Key]
      implicit val EitherKeyT: Type[Either[ConfigDecodingError, Key]] = RTypes.ReaderResult[Key]

      // `String` keys keep the fast path (the key is used as is) — but not a value type wrapping a `String` (an
      // AnyVal / opaque / Iron / neotype newtype over `String`): that one is read with its own `ConfigReader`, so its
      // validation runs. Any other key type is read from the key's string value with its own `ConfigReader` —
      // summoned or derived: a value type, an enum of case objects, ... — and its failures are reported under the
      // key (issue #416).
      val keyReaderMIO: MIO[Option[Expr[ConfigReader[Key]]]] =
        if (isPlainStringKey[Key])
          MIO.pure(None)
        else
          LambdaBuilder
            .of1[ConfigValue]("keyValue")
            .traverse { keyValueExpr =>
              deriveReaderRecursively[Key](using rctx.nest[Key](keyValueExpr))
            }
            .map { keyBuilder =>
              val decodeKeyFn = keyBuilder.build[Either[ConfigDecodingError, Key]]
              Some(Expr.quote(SConfigDerivationUtils.readerFromFn[Key](Expr.splice(decodeKeyFn)))): Option[
                Expr[ConfigReader[Key]]
              ]
            }

      keyReaderMIO.flatMap { keyReaderOpt =>
        LambdaBuilder
          .of1[ConfigValue]("valueValue")
          .traverse { valueValueExpr =>
            deriveReaderRecursively[Value](using rctx.nest[Value](valueValueExpr))
          }
          .map { builder =>
            val decodeFn = builder.build[Either[ConfigDecodingError, Value]]
            val factoryExpr = isMap.factory
            val buildStep = isMap.build

            val readLoop: Expr[scala.collection.mutable.Builder[Pair, CtorResult]] = keyReaderOpt match {
              case None =>
                Expr.quote {
                  val mapBuilder = Expr.splice(factoryExpr).newBuilder
                  val reader = SConfigDerivationUtils.readerFromFn(Expr.splice(decodeFn))
                  val obj = SConfigDerivationUtils.asObject(Expr.splice(rctx.value)) match {
                    case Right(o) => o
                    case Left(e)  => throw new SConfigDerivationUtils.CollectionBuildException(e)
                  }
                  val iter = {
                    import scala.jdk.CollectionConverters.*
                    obj.entrySet().iterator().asScala
                  }
                  // Every value is read and all failures are reported (each under its key), as upstream PureConfig's
                  // `mapObject` does.
                  val failures = new SConfigDerivationUtils.FailureAccumulator
                  while (iter.hasNext) {
                    val entry = iter.next()
                    reader.from(entry.getValue) match {
                      case Right(v) =>
                        if (failures.isEmpty)
                          mapBuilder += Expr.splice(
                            isMap.pair(Expr.quote(entry.getKey.asInstanceOf[Key]), Expr.quote(v))
                          )
                      case Left(e) => failures.add(e.withParentPath(entry.getKey))
                    }
                  }
                  failures.throwIfAny()
                  mapBuilder
                }

              case Some(keyReaderExpr) =>
                Expr.quote {
                  val mapBuilder = Expr.splice(factoryExpr).newBuilder
                  val reader = SConfigDerivationUtils.readerFromFn(Expr.splice(decodeFn))
                  val keyReader = Expr.splice(keyReaderExpr)
                  val obj = SConfigDerivationUtils.asObject(Expr.splice(rctx.value)) match {
                    case Right(o) => o
                    case Left(e)  => throw new SConfigDerivationUtils.CollectionBuildException(e)
                  }
                  val iter = {
                    import scala.jdk.CollectionConverters.*
                    obj.entrySet().iterator().asScala
                  }
                  // Every key and value is read and all failures are reported (each under its key), as upstream
                  // PureConfig's `mapObject` does; a key that its reader cannot read fails under that key.
                  val failures = new SConfigDerivationUtils.FailureAccumulator
                  while (iter.hasNext) {
                    val entry = iter.next()
                    val keyStr = entry.getKey
                    keyReader.from(SConfigDerivationUtils.stringValue(keyStr)) match {
                      case Right(key) =>
                        reader.from(entry.getValue) match {
                          case Right(v) =>
                            if (failures.isEmpty)
                              mapBuilder += Expr.splice(isMap.pair(Expr.quote(key), Expr.quote(v)))
                          case Left(e) => failures.add(e.withParentPath(keyStr))
                        }
                      case Left(e) => failures.add(e.withParentPath(keyStr))
                    }
                  }
                  failures.throwIfAny()
                  mapBuilder
                }
            }
            val buildResultExpr = buildStep.ctor(readLoop)

            buildStep match {
              case _: CtorLikeOf.PlainValue[?, ?] =>
                Rule.matched(Expr.quote {
                  try Right(Expr.splice(buildResultExpr.asInstanceOf[Expr[A]]))
                  catch {
                    case e: SConfigDerivationUtils.CollectionBuildException => Left(e.error)
                  }
                })

              case _: CtorLikeOf.EitherStringOrValue[?, ?] =>
                val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[String, A]]]
                Rule.matched(Expr.quote {
                  try
                    Expr.splice(eitherExpr) match {
                      case Right(value) => Right(value)
                      case Left(err)    => Left(SConfigDerivationUtils.liftStringError(err))
                    }
                  catch {
                    case e: SConfigDerivationUtils.CollectionBuildException => Left(e.error)
                  }
                })

              case _: CtorLikeOf.EitherIterableStringOrValue[?, ?] =>
                val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[Iterable[String], A]]]
                Rule.matched(Expr.quote {
                  try
                    Expr.splice(eitherExpr) match {
                      case Right(value) => Right(value)
                      case Left(errs)   =>
                        Left(SConfigDerivationUtils.liftStringError(errs.mkString("\n")))
                    }
                  catch {
                    case e: SConfigDerivationUtils.CollectionBuildException => Left(e.error)
                  }
                })

              case _: CtorLikeOf.EitherThrowableOrValue[?, ?] =>
                val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[Throwable, A]]]
                Rule.matched(Expr.quote {
                  try
                    Expr.splice(eitherExpr) match {
                      case Right(value) => Right(value)
                      case Left(err)    =>
                        Left(SConfigDerivationUtils.liftStringError(err.getMessage))
                    }
                  catch {
                    case e: SConfigDerivationUtils.CollectionBuildException => Left(e.error)
                  }
                })

              case _: CtorLikeOf.EitherIterableThrowableOrValue[?, ?] =>
                val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[Iterable[Throwable], A]]]
                Rule.matched(Expr.quote {
                  try
                    Expr.splice(eitherExpr) match {
                      case Right(value) => Right(value)
                      case Left(errs)   =>
                        Left(SConfigDerivationUtils.liftStringError(errs.map(_.getMessage).mkString("\n")))
                    }
                  catch {
                    case e: SConfigDerivationUtils.CollectionBuildException => Left(e.error)
                  }
                })
            }
          }
      }
    }
  }
}
