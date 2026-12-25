package hearth.kindlings.jsoniterderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

import com.github.plokhotnyuk.jsoniter_scala.core.JsonReader
import hearth.kindlings.jsoniterderivation.internal.runtime.JsoniterDerivationUtils

trait DecoderHandleAsCollectionRuleImpl {
  this: CodecMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  object DecoderHandleAsCollectionRule extends DecoderDerivationRule("handle as collection or map when possible") {

    def apply[A: DecoderCtx]: MIO[Rule.Applicability[Expr[A]]] =
      Log.info(s"Attempting to handle ${Type[A].prettyPrint} as a collection or map") >> {
        Type[A] match {
          case IsCollection(isCollection) =>
            // A map is an `IsCollectionOf` whose proof is an `IsMapOf`. Parse `IsCollection` ONCE and dispatch on
            // that, instead of the old map-rule (`IsMap.parse` = `IsCollection.parse` + cast) followed by a separate
            // collection rule that parsed `IsCollection` again — every non-map field paid for the parse twice.
            import isCollection.Underlying as Item
            val acceptsNull = nullAsEmpty[A, Item](isCollection.value)
            isCollection.value.asMap match {
              case Some(isMapOf) =>
                DecoderHandleAsMapRule
                  .decodeMapEntries[A, Item](isMapOf)
                  .map(rejectingNullUnlessAllowed(_, acceptsNull, isMap = true))
              case None if isNonEmptyList[A] =>
                decodeNonEmptyList[A, Item]
              case None =>
                implicit val JsonReaderT: Type[JsonReader] = CTypes.JsonReader
                (if (dctx.evaluatedConfig.isDefined) decodeCollectionInline[A, Item](isCollection.value)
                 else decodeCollectionViaHelper[A, Item](isCollection.value))
                  .map(rejectingNullUnlessAllowed(_, acceptsNull, isMap = false))
            }

          case _ =>
            MIO.pure(Rule.yielded(s"The type ${Type[A].prettyPrint} is not a collection or map"))
        }
      }

    /** `allowNullForCollections` off: a JSON `null` of a collection or map that would decode it as empty is rejected,
      * as in jsoniter-scala (`expected '['`, `'{'` for maps written as JSON objects).
      */
    @scala.annotation.nowarn("msg=is never used")
    private[compiletime] def rejectingNullUnlessAllowed[A: DecoderCtx](
        applicability: Rule.Applicability[Expr[A]],
        acceptsNull: Boolean,
        isMap: Boolean
    ): Rule.Applicability[Expr[A]] =
      if (!acceptsNull || dctx.evaluatedConfig.exists(_.allowNullForCollections)) applicability
      else
        applicability match {
          case Rule.Applicability.Matched(decode) =>
            implicit val ByteT: Type[Byte] = CTypes.Byte
            val token: Expr[Byte] = dctx.evaluatedConfig match {
              case Some(c) => Expr((if (isMap && !c.mapAsArray) '{' else '[').toByte)
              case None    =>
                if (isMap) Expr.quote(if (Expr.splice(dctx.config).mapAsArray) '['.toByte else '{'.toByte)
                else Expr('['.toByte)
            }
            val reject: Expr[Unit] = Expr.quote {
              JsoniterDerivationUtils.rejectNullCollection(Expr.splice(dctx.reader), Expr.splice(token))
            }
            Rule.matched(dctx.evaluatedConfig match {
              case Some(_) =>
                Expr.quote {
                  Expr.splice(reject)
                  Expr.splice(decode)
                }
              case None =>
                Expr.quote {
                  if (!Expr.splice(dctx.config).allowNullForCollections) Expr.splice(reject)
                  Expr.splice(decode)
                }
            })
          case other => other
        }

    /** `scala.collection.immutable.::` (a non-empty `List`): an `IsCollection` (Hearth's provider builds it from a
      * `List`, failing for an empty one), decoded as jsoniter-scala does (see [[decodeNonEmptyList]]).
      */
    private def isNonEmptyList[A: Type]: Boolean = Type[A] <:< Type.of[scala.collection.immutable.::[Any]]

    /** As in jsoniter-scala: a non-empty JSON array; `[]` and anything else (also `null`: the `nullValue` of `::` is
      * `null`) fail with `expected non-empty JSON array` - at the opening token, not after reading the array as the
      * generic collection decoding would. (`[]` and `null` of a field with a default value decode as the default, see
      * `withFieldDefault`.)
      */
    @scala.annotation.nowarn("msg=is never used")
    private def decodeNonEmptyList[A: DecoderCtx, Item: Type]: MIO[Rule.Applicability[Expr[A]]] = {
      implicit val JsonReaderT: Type[JsonReader] = CTypes.JsonReader
      deriveDecoderRecursively[Item](using dctx.nest[Item](dctx.reader)).map { decodeItemExpr =>
        Rule.matched(Expr.quote {
          val reader = Expr.splice(dctx.reader)
          if (!reader.isNextToken('['.toByte) || reader.isNextToken(']'.toByte))
            reader.decodeError("expected non-empty JSON array")
          else {
            reader.rollbackToken()
            val buffer = new scala.collection.mutable.ListBuffer[Item]
            buffer += Expr.splice(decodeItemExpr)
            while (reader.isNextToken(','.toByte)) buffer += Expr.splice(decodeItemExpr)
            if (!reader.isCurrentToken(']'.toByte)) reader.arrayEndOrCommaError()
            buffer.toList.asInstanceOf[A]
          }
        })
      }
    }

    /** As in jsoniter-scala, `setMaxInsertNumber` limits only sets (not other collections, nor bit sets). */
    @scala.annotation.nowarn("msg=is never used")
    private def isSet[A: Type, Item: Type]: Boolean = Type[A] <:< Type.of[scala.collection.Set[Item]]

    /** As in jsoniter-scala, a JSON `null` decodes as an empty collection (the codec's `nullValue`), for collections
      * that have a plain empty instance (not `::` or non-empty collections built with a smart constructor).
      */
    @scala.annotation.nowarn("msg=is never used")
    private[compiletime] def nullAsEmpty[A: Type, Item](isCollection: IsCollectionOf[A, Item]): Boolean =
      !(Type[A] <:< Type.of[scala.collection.immutable.::[Any]]) && (isCollection.build match {
        case _: CtorLikeOf.PlainValue[?, ?] => true
        case _                              => false
      })

    @scala.annotation.nowarn("msg=is never used")
    private def decodeCollectionInline[A: DecoderCtx, Item: Type](
        isCollection: IsCollectionOf[A, Item]
    )(implicit JsonReaderT: Type[JsonReader]): MIO[Rule.Applicability[Expr[A]]] = {
      @scala.annotation.nowarn("msg=is never used")
      implicit val IntT: Type[Int] = CTypes.Int
      @scala.annotation.nowarn("msg=is never used")
      implicit val BooleanT: Type[Boolean] = CTypes.Boolean
      val maxInserts = if (isSet[A, Item]) dctx.evaluatedConfig.get.setMaxInsertNumber else Int.MaxValue
      val acceptsNull = nullAsEmpty[A, Item](isCollection)
      import isCollection.CtorResult
      deriveDecoderRecursively[Item](using dctx.nest[Item](dctx.reader)).map { decodeItemExpr =>
        val factoryExpr = isCollection.factory
        val buildStep = isCollection.build

        val readLoop: Expr[scala.collection.mutable.Builder[Item, CtorResult]] = Expr.quote {
          val reader = Expr.splice(dctx.reader)
          val collBuilder = Expr.splice(factoryExpr).newBuilder
          if (
            JsoniterDerivationUtils.openArray(reader, Expr.splice(Expr(acceptsNull))) && !reader.isNextToken(']'.toByte)
          ) {
            reader.rollbackToken()
            // as jsoniter-scala: checked after every insert (so a limit of 0 rejects the first element)
            var count: Int = 1
            collBuilder += Expr.splice(decodeItemExpr)
            if (count > Expr.splice(Expr(maxInserts))) reader.decodeError("too many set inserts")
            while (reader.isNextToken(','.toByte)) {
              count += 1
              collBuilder += Expr.splice(decodeItemExpr)
              if (count > Expr.splice(Expr(maxInserts))) reader.decodeError("too many set inserts")
            }
            if (!reader.isCurrentToken(']'.toByte)) reader.decodeError("expected ']' or ','")
          }
          collBuilder
        }
        val buildResultExpr = buildStep.ctor(readLoop)

        buildStep match {
          case _: CtorLikeOf.PlainValue[?, ?] =>
            Rule.matched(buildResultExpr.asInstanceOf[Expr[A]])

          case _: CtorLikeOf.EitherStringOrValue[?, ?] =>
            val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[String, A]]]
            Rule.matched(Expr.quote {
              Expr.splice(eitherExpr) match {
                case Right(value) => value
                case Left(err)    => Expr.splice(dctx.reader).decodeError(err)
              }
            })

          case _: CtorLikeOf.EitherIterableStringOrValue[?, ?] =>
            val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[Iterable[String], A]]]
            Rule.matched(Expr.quote {
              Expr.splice(eitherExpr) match {
                case Right(value) => value
                case Left(errs)   => Expr.splice(dctx.reader).decodeError(errs.mkString(", "))
              }
            })

          case _: CtorLikeOf.EitherThrowableOrValue[?, ?] =>
            val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[Throwable, A]]]
            Rule.matched(Expr.quote {
              Expr.splice(eitherExpr) match {
                case Right(value) => value
                case Left(err)    => Expr.splice(dctx.reader).decodeError(err.getMessage)
              }
            })

          case _: CtorLikeOf.EitherIterableThrowableOrValue[?, ?] =>
            val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[Iterable[Throwable], A]]]
            Rule.matched(Expr.quote {
              Expr.splice(eitherExpr) match {
                case Right(value) => value
                case Left(errs)   =>
                  val iter = errs.iterator
                  if (iter.hasNext) Expr.splice(dctx.reader).decodeError(iter.next().getMessage)
                  else Expr.splice(dctx.reader).decodeError("collection construction failed")
              }
            })
        }
      }
    }

    private def decodeCollectionViaHelper[A: DecoderCtx, Item: Type](
        isCollection: IsCollectionOf[A, Item]
    )(implicit JsonReaderT: Type[JsonReader]): MIO[Rule.Applicability[Expr[A]]] = {
      @scala.annotation.nowarn("msg=is never used")
      implicit val IntT: Type[Int] = CTypes.Int
      @scala.annotation.nowarn("msg=is never used")
      implicit val BooleanT: Type[Boolean] = CTypes.Boolean
      import isCollection.CtorResult
      LambdaBuilder
        .of1[JsonReader]("itemReader")
        .traverse { itemReaderExpr =>
          deriveDecoderRecursively[Item](using dctx.nest[Item](itemReaderExpr))
        }
        .map { builder =>
          val decodeFn = builder.build[Item]
          val factoryExpr = isCollection.factory
          val buildStep = isCollection.build

          val limited = isSet[A, Item]
          val acceptsNull = nullAsEmpty[A, Item](isCollection)
          val readLoop: Expr[scala.collection.mutable.Builder[Item, CtorResult]] = Expr.quote {
            val decodeFnVal = Expr.splice(decodeFn)
            val reader = Expr.splice(dctx.reader)
            val maxInserts =
              if (Expr.splice(Expr(limited))) Expr.splice(dctx.config).setMaxInsertNumber else Int.MaxValue
            val collBuilder = Expr.splice(factoryExpr).newBuilder
            if (
              JsoniterDerivationUtils.openArray(reader, Expr.splice(Expr(acceptsNull))) &&
              !reader.isNextToken(']'.toByte)
            ) {
              reader.rollbackToken()
              var count: Int = 1
              collBuilder += decodeFnVal(reader)
              if (count > maxInserts) reader.decodeError("too many set inserts")
              while (reader.isNextToken(','.toByte)) {
                count += 1
                collBuilder += decodeFnVal(reader)
                if (count > maxInserts) reader.decodeError("too many set inserts")
              }
              if (!reader.isCurrentToken(']'.toByte)) reader.decodeError("expected ']' or ','")
            }
            collBuilder
          }
          val buildResultExpr = buildStep.ctor(readLoop)

          buildStep match {
            case _: CtorLikeOf.PlainValue[?, ?] =>
              Rule.matched(buildResultExpr.asInstanceOf[Expr[A]])

            case _: CtorLikeOf.EitherStringOrValue[?, ?] =>
              val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[String, A]]]
              Rule.matched(Expr.quote {
                Expr.splice(eitherExpr) match {
                  case Right(value) => value
                  case Left(err)    => Expr.splice(dctx.reader).decodeError(err)
                }
              })

            case _: CtorLikeOf.EitherIterableStringOrValue[?, ?] =>
              val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[Iterable[String], A]]]
              Rule.matched(Expr.quote {
                Expr.splice(eitherExpr) match {
                  case Right(value) => value
                  case Left(errs)   => Expr.splice(dctx.reader).decodeError(errs.mkString(", "))
                }
              })

            case _: CtorLikeOf.EitherThrowableOrValue[?, ?] =>
              val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[Throwable, A]]]
              Rule.matched(Expr.quote {
                Expr.splice(eitherExpr) match {
                  case Right(value) => value
                  case Left(err)    => Expr.splice(dctx.reader).decodeError(err.getMessage)
                }
              })

            case _: CtorLikeOf.EitherIterableThrowableOrValue[?, ?] =>
              val eitherExpr = buildResultExpr.asInstanceOf[Expr[Either[Iterable[Throwable], A]]]
              Rule.matched(Expr.quote {
                Expr.splice(eitherExpr) match {
                  case Right(value) => value
                  case Left(errs)   =>
                    val iter = errs.iterator
                    if (iter.hasNext) Expr.splice(dctx.reader).decodeError(iter.next().getMessage)
                    else Expr.splice(dctx.reader).decodeError("collection construction failed")
                }
              })
          }
        }
    }
  }

}
