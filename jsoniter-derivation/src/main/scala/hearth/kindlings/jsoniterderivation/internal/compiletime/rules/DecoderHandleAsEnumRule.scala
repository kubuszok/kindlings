package hearth.kindlings.jsoniterderivation.internal.compiletime
package rules

import hearth.fp.DirectStyle.runSafe
import hearth.MacroCommons
import hearth.fp.data.NonEmptyList
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.jsoniterderivation.JsoniterConfig
import hearth.kindlings.jsoniterderivation.internal.runtime.JsoniterDerivationUtils
import com.github.plokhotnyuk.jsoniter_scala.core.JsonReader

trait DecoderHandleAsEnumRuleImpl {
  this: CodecMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  object DecoderHandleAsEnumRule extends DecoderDerivationRule("handle as enum when possible") {

    def apply[A: DecoderCtx]: MIO[Rule.Applicability[Expr[A]]] =
      Log.info(s"Attempting to handle ${Type[A].prettyPrint} as an enum") >> {
        Enum.parse[A].toEither match {
          case Right(enumm) =>
            // Note: caching is handled by deriveDecoderRecursively — do NOT call setHelper here.
            decodeEnumCases[A](enumm).map(Rule.matched)
          case Left(reason) =>
            MIO.pure(Rule.yielded(reason))
        }
      }

    @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
    private def decodeEnumCases[A: DecoderCtx](
        enumm: Enum[A]
    ): MIO[Expr[A]] = {
      implicit val JsonReaderT: Type[JsonReader] = CTypes.JsonReader
      implicit val StringT: Type[String] = CTypes.String
      implicit val ListStringT: Type[List[String]] = CTypes.ListString

      // Use exhaustive (leaf) children to flatten nested sealed trait hierarchies.
      // This ensures intermediate sealed traits like MotorVehicle in Vehicle > MotorVehicle > Truck
      // are skipped — only concrete leaf types (Truck, Motorcycle, Bicycle) are decoded.
      val childrenList = adtLeaves[A](enumm)

      // Check at compile time if all children are singletons (case objects with no fields)
      val isJavaEnum = isJavaEnumType[A]
      val allCaseObjects = Type[A].isEnumeration || isJavaEnum ||
        childrenList.forall { case (_, child) =>
          SingletonValue.unapply(child.Underlying).isDefined
        }

      NonEmptyList.fromList(childrenList) match {
        case None =>
          MIO.pure(Expr.quote {
            Expr
              .splice(dctx.reader)
              .decodeError(
                "Enum " + Expr.splice(Expr(Type[A].prettyPrint)) + " has no subtypes"
              ): A
          })

        case Some(children) =>
          val isScalaEnumeration = Type[A].isEnumeration
          val isEnumerationOrJavaEnum = isScalaEnumeration || isJavaEnum

          // For each child: a wrapper-mode decoder (`{"Leaf":{...}}`; singletons skip the inner object), an inline
          // (discriminator-mode) decoder, and for singletons a string decoder (`"Leaf"`).
          children
            .parTraverse { case (childName, child) =>
              import child.Underlying as ChildType
              val isSingleton = SingletonValue.unapply(Type[ChildType]).isDefined || isEnumerationOrJavaEnum
              Log.namedScope(s"Deriving decoder for enum case $childName: ${Type[ChildType].prettyPrint}") {
                for {
                  // (with a config known at compile time only the mode it selects: unused helpers would be
                  // "never used" warnings in the user's code)
                  wrapper <-
                    if (isEnumerationOrJavaEnum || dctx.evaluatedConfig.exists(_.discriminatorFieldName.isDefined))
                      MIO.pure(None)
                    else
                      deriveChildDecoder[A, ChildType](childName, sealedClassAsLeaf[A, ChildType](enumm)).map(Some(_))
                  inline <-
                    if (isEnumerationOrJavaEnum || dctx.evaluatedConfig.exists(_.discriminatorFieldName.isEmpty))
                      MIO.pure(None)
                    else deriveChildDecoderInline[A, ChildType](childName).map(Some(_))
                  stringEnum <-
                    if (isSingleton) deriveChildDecoderStringEnum[A, ChildType](childName).map(Some(_))
                    else MIO.pure(None)
                  enumId <-
                    if (isScalaEnumeration) deriveChildDecoderEnumId[A, ChildType](childName).map(Some(_))
                    else MIO.pure(None)
                } yield (wrapper, inline, stringEnum, enumId)
              }
            }
            .map { allDispatchers =>
              val wrapperLeaves = allDispatchers.toList.flatMap(_._1)
              val wrapperDispatchers: List[(Expr[String], Expr[JsonReader], Expr[A]) => Expr[A]] =
                wrapperLeaves.map { case (leafName, decode) =>
                  (typeName: Expr[String], reader: Expr[JsonReader], elseExpr: Expr[A]) =>
                    Expr.quote {
                      if (Expr.splice(leafName) == Expr.splice(typeName)) Expr.splice(decode(reader))
                      else Expr.splice(elseExpr)
                    }
                }
              // Leaves with user-provided codecs re-read the whole object (see deriveChildDecoderInline).
              val markLeaves: Expr[Boolean] = Expr(childrenList.exists { case (_, child) =>
                import child.Underlying as ChildType
                hasUserCodecAsLeaf[ChildType] && !ignoresLeafCodecs(dctx.evaluatedConfig)
              })
              val inlineLeaves = allDispatchers.toList.flatMap(_._2)
              val inlineDispatchers: List[(Expr[String], Expr[JsonReader], Expr[Boolean], Expr[A]) => Expr[A]] =
                inlineLeaves.map { case (leafName, decode) =>
                  (typeName: Expr[String], reader: Expr[JsonReader], afterOpen: Expr[Boolean], elseExpr: Expr[A]) =>
                    Expr.quote {
                      if (Expr.splice(leafName) == Expr.splice(typeName)) Expr.splice(decode(reader, afterOpen))
                      else Expr.splice(elseExpr)
                    }
                }
              val stringLeaves = allDispatchers.toList.flatMap(_._3)
              val stringDispatchers: List[(Expr[String], Expr[JsonReader], Expr[A]) => Expr[A]] =
                stringLeaves.map { case (leafName, value) =>
                  (typeName: Expr[String], _: Expr[JsonReader], elseExpr: Expr[A]) =>
                    Expr.quote {
                      if (Expr.splice(leafName) == Expr.splice(typeName)) Expr.splice(value)
                      else Expr.splice(elseExpr)
                    }
                }
              val enumIdDispatchers = allDispatchers.toList.flatMap(_._4)

              implicit val IntT: Type[Int] = CTypes.Int
              implicit val BooleanT: Type[Boolean] = CTypes.Boolean

              // jsoniter-scala's errors: `illegal value of discriminator field "type"` in discriminator mode,
              // `illegal discriminator` for an unknown wrapper key / object name, `illegal enum value "X"` for enums.
              val wrapperError: Expr[String] => Expr[A] =
                _ =>
                  Expr.quote(
                    JsoniterDerivationUtils.unknownDiscriminator[A](Expr.splice(dctx.reader), null.asInstanceOf[String])
                  )
              val enumValueError: Expr[String] => Expr[A] =
                name => Expr.quote(Expr.splice(dctx.reader).enumValueError(Expr.splice(name)): A)
              val inlineError: Expr[A] = Expr.quote {
                JsoniterDerivationUtils.unknownDiscriminator[A](
                  Expr.splice(dctx.reader),
                  (Expr.splice(dctx.config).discriminatorFieldName match {
                    case Some(name) => name; case _ => null.asInstanceOf[String]
                  })
                )
              }

              // Per project rule 5, [[LambdaBuilder]] is reserved for collection / Optional iteration lambdas.
              // The dispatch functions built here are spliced into runtime helper calls; each `dispatcher` is a
              // closure composing its body with the active Quotes, so a direct cross-quotes function literal works.
              def dispatchLambda(
                  dispatchers: List[(Expr[String], Expr[JsonReader], Expr[A]) => Expr[A]],
                  error: Expr[String] => Expr[A]
              ): Expr[String => A] =
                Expr.quote { (typeName: String) =>
                  Expr.splice {
                    Expr.foldRightChunked(dispatchers, error(Expr.quote(typeName))) { case (dispatcher, elseExpr) =>
                      dispatcher(Expr.quote(typeName), dctx.reader, elseExpr)
                    }
                  }
                }

              val intDispatchLambda: Expr[Int => A] =
                Expr.quote { (enumId: Int) =>
                  Expr.splice {
                    Expr.foldRightChunked(
                      enumIdDispatchers,
                      Expr.quote(Expr.splice(dctx.reader).decodeError("illegal enum value " + enumId): A)
                    ) { case (dispatcher, elseExpr) =>
                      dispatcher(Expr.quote(enumId), dctx.reader, elseExpr)
                    }
                  }
                }

              def inlineDispatchLambda: Expr[(String, Boolean) => A] =
                Expr.quote { (typeName: String, afterOpen: Boolean) =>
                  Expr.splice {
                    Expr.foldRightChunked(inlineDispatchers, inlineError) { case (dispatcher, elseExpr) =>
                      dispatcher(Expr.quote(typeName), dctx.reader, Expr.quote(afterOpen), elseExpr)
                    }
                  }
                }

              if (isEnumerationOrJavaEnum) {
                // As in jsoniter-scala: Java enum and Enumeration values are always JSON strings (or the
                // Enumeration value's id with useScalaEnumValueId), whatever the discriminator settings.
                val byName = dispatchLambda(stringDispatchers, enumValueError)
                def byId: Expr[A] = Expr.quote {
                  JsoniterDerivationUtils
                    .readScalaEnumValueId[A](Expr.splice(dctx.reader), Expr.splice(dctx.stringifiedExpr))(
                      Expr.splice(intDispatchLambda)
                    )
                }
                def byString: Expr[A] =
                  Expr.quote(JsoniterDerivationUtils.readEnumAsString[A](Expr.splice(dctx.reader))(Expr.splice(byName)))
                if (isScalaEnumeration) dctx.evaluatedConfig.map(_.useScalaEnumValueId) match {
                  case Some(true)  => byId
                  case Some(false) => byString
                  case None        =>
                    Expr.quote {
                      if (Expr.splice(dctx.config).useScalaEnumValueId) Expr.splice(byId) else Expr.splice(byString)
                    }
                }
                else
                  Expr.quote(JsoniterDerivationUtils.readEnumAsString[A](Expr.splice(dctx.reader))(Expr.splice(byName)))
              } else {
                val wrapperFn = dispatchLambda(wrapperDispatchers, wrapperError)
                val inlineFn = inlineDispatchLambda
                // Singletons as strings: in wrapper mode (`"Leaf"`, unless circeLikeObjectEncoding), and with
                // enumAsStrings for ADTs of case objects only. Objects are accepted on decoding too.
                val stringFn: Option[Expr[String => A]] =
                  if (stringDispatchers.isEmpty) None
                  else
                    Some(
                      dispatchLambda(stringDispatchers, wrapperError)
                    ) // as jsoniter-scala: `illegal discriminator` (Java enums / Enumeration: `illegal enum value`)
                val enumAsStringsApplies: Expr[Boolean] =
                  if (allCaseObjects) Expr.quote(Expr.splice(dctx.config).enumAsStrings) else Expr(false)
                // jsoniter-scala's error for a token that is neither a string nor an object without a discriminator:
                // `expected '"'` for ADTs of case objects only, `expected '"' or '{'` for ADTs of case objects and
                // classes; when strings are not accepted (no case objects, or circeLikeObjectEncoding) its Scala 2 macro
                // says `expected '{'` and its Scala 3 one `expected '"' or '{'`.
                val objectOnlyError: String = if (Environment.isScala3) "expected '\"' or '{'" else "expected '{'"
                val notStringOrObjectError: Expr[String] =
                  if (stringFn.isEmpty) Expr(objectOnlyError)
                  else {
                    val withStrings = if (allCaseObjects) "expected '\"'" else "expected '\"' or '{'"
                    // The same message either way (Scala 3, case classes too), or a config known at compile time:
                    // no runtime choice.
                    if (withStrings == objectOnlyError) Expr(withStrings)
                    else
                      dctx.evaluatedConfig match {
                        case Some(c) => Expr(if (c.circeLikeObjectEncoding) objectOnlyError else withStrings)
                        case None    =>
                          Expr.quote {
                            if (Expr.splice(dctx.config).circeLikeObjectEncoding) Expr.splice(Expr(objectOnlyError))
                            else Expr.splice(Expr(withStrings))
                          }
                      }
                  }
                // As in jsoniter-scala, an unknown discriminator value is reported where it was read, also when the
                // discriminator is not the first key (before the object is re-read from its start).
                val leafNameChecks: List[Expr[String] => Expr[Boolean]] = childrenList.map { case (childName, child) =>
                  import child.Underlying as ChildType
                  val leafName = enumLeafNameExpr[A, ChildType](childName, dctx.config, dctx.evaluatedConfig)
                  (typeName: Expr[String]) => Expr.quote(Expr.splice(leafName) == Expr.splice(typeName))
                }
                def anyLeafName(typeName: Expr[String]): Expr[Boolean] =
                  Expr.foldRightChunked(leafNameChecks, Expr(false)) { (check, acc) =>
                    Expr.quote(Expr.splice(check(typeName)) || Expr.splice(acc))
                  }
                val isLeafName: Expr[String => Boolean] = Expr.quote { (typeName: String) =>
                  Expr.splice(anyLeafName(Expr.quote(typeName)))
                }
                // With a config known at compile time only the applicable reading is generated (no runtime branch on
                // the discriminator, circeLikeObjectEncoding, enumAsStrings, requireDiscriminatorFirst; only the
                // dispatch function that is used).
                dctx.evaluatedConfig match {
                  case Some(c) =>
                    val readObject: Expr[A] = c.discriminatorFieldName match {
                      case Some(field) if c.requireDiscriminatorFirst && !childrenList.exists { case (_, child) =>
                            import child.Underlying as ChildType
                            hasUserCodecAsLeaf[ChildType] && !ignoresLeafCodecs(dctx.evaluatedConfig)
                          } =>
                        // As `JsonCodecMaker`: the discriminator's key and value are read into the reader's char buffer
                        // and compared in place - no `String` allocated, no dispatch function. (A leaf with a
                        // user-provided codec re-reads the whole object from a mark: `readWithDiscriminator` below.)
                        val reader = dctx.reader
                        def dispatch(valueLen: Expr[Int]): Expr[A] =
                          Expr.foldRightChunked(inlineLeaves, inlineError) { case ((leafName, decode), elseExpr) =>
                            Expr.quote {
                              if (Expr.splice(reader).isCharBufEqualsTo(Expr.splice(valueLen), Expr.splice(leafName)))
                                Expr.splice(decode(reader, Expr(false)))
                              else Expr.splice(elseExpr)
                            }
                          }
                        Expr.quote {
                          if (!Expr.splice(reader).isNextToken('{'.toByte))
                            Expr.splice(reader).decodeError("expected '{'")
                          if (
                            !Expr
                              .splice(reader)
                              .isCharBufEqualsTo(Expr.splice(reader).readKeyAsCharBuf(), Expr.splice(Expr(field)))
                          ) Expr.splice(reader).decodeError(Expr.splice(Expr("expected key: \"" + field + "\"")))
                          val valueLen = Expr.splice(reader).readStringAsCharBuf()
                          Expr.splice(dispatch(Expr.quote(valueLen)))
                        }
                      case Some(field) =>
                        Expr.quote {
                          JsoniterDerivationUtils
                            .readWithDiscriminator[A](
                              Expr.splice(dctx.reader),
                              Expr.splice(Expr(field)),
                              Expr.splice(Expr(c.requireDiscriminatorFirst)),
                              Expr.splice(markLeaves),
                              Expr.splice(isLeafName)
                            )(
                              Expr.splice(inlineFn)
                            )
                        }
                      case None =>
                        // As `JsonCodecMaker`: the leaf key is read into the reader's char buffer and compared with
                        // the leaf names in place - no `String` allocated for the key, no dispatch function.
                        val reader = dctx.reader
                        def dispatch(keyLen: Expr[Int]): Expr[A] =
                          Expr.foldRightChunked(wrapperLeaves, wrapperError(Expr.quote(null.asInstanceOf[String]))) {
                            case ((leafName, decode), elseExpr) =>
                              Expr.quote {
                                if (Expr.splice(reader).isCharBufEqualsTo(Expr.splice(keyLen), Expr.splice(leafName)))
                                  Expr.splice(decode(reader))
                                else Expr.splice(elseExpr)
                              }
                          }
                        Expr.quote {
                          if (!Expr.splice(reader).isNextToken('{'.toByte))
                            Expr.splice(reader).decodeError(Expr.splice(notStringOrObjectError))
                          val keyLen = Expr.splice(reader).readKeyAsCharBuf()
                          val value = Expr.splice(dispatch(Expr.quote(keyLen)))
                          if (!Expr.splice(reader).isNextToken('}'.toByte)) Expr.splice(reader).objectEndOrCommaError()
                          value
                        }
                    }
                    stringFn match {
                      case Some(_) =>
                        val readsStrings =
                          (c.discriminatorFieldName.isEmpty && !c.circeLikeObjectEncoding) ||
                            (allCaseObjects && c.enumAsStrings)
                        val onString: Expr[A] =
                          if (readsStrings) {
                            // As `JsonCodecMaker`: the name is read into the reader's char buffer and compared in
                            // place (no `String`, no dispatch function).
                            val reader = dctx.reader
                            def dispatch(nameLen: Expr[Int]): Expr[A] =
                              Expr.foldRightChunked(stringLeaves, wrapperError(Expr.quote(null.asInstanceOf[String]))) {
                                case ((leafName, value), elseExpr) =>
                                  Expr.quote {
                                    if (
                                      Expr.splice(reader).isCharBufEqualsTo(Expr.splice(nameLen), Expr.splice(leafName))
                                    ) Expr.splice(value)
                                    else Expr.splice(elseExpr)
                                  }
                              }
                            Expr.quote {
                              Expr.splice(reader).rollbackToken()
                              val nameLen = Expr.splice(reader).readStringAsCharBuf()
                              Expr.splice(dispatch(Expr.quote(nameLen)))
                            }
                          } else if (c.discriminatorFieldName.isEmpty)
                            Expr.quote(Expr.splice(dctx.reader).decodeError(Expr.splice(Expr(objectOnlyError))): A)
                          else Expr.quote(Expr.splice(dctx.reader).decodeError("expected '{'"): A)
                        Expr.quote {
                          if (Expr.splice(dctx.reader).isNextToken('"'.toByte)) Expr.splice(onString)
                          else {
                            Expr.splice(dctx.reader).rollbackToken()
                            Expr.splice(readObject)
                          }
                        }
                      case None => readObject
                    }
                  case None =>
                    stringFn match {
                      case Some(strings) =>
                        Expr.quote {
                          val config = Expr.splice(dctx.config)
                          val reader = Expr.splice(dctx.reader)
                          if (reader.isNextToken('"'.toByte)) {
                            if (
                              (config.discriminatorFieldName.isEmpty && !config.circeLikeObjectEncoding) ||
                              Expr.splice(enumAsStringsApplies)
                            ) {
                              reader.rollbackToken()
                              JsoniterDerivationUtils.readEnumAsString[A](reader)(Expr.splice(strings))
                            } else if (config.discriminatorFieldName.isEmpty)
                              reader.decodeError(Expr.splice(Expr(objectOnlyError)))
                            else reader.decodeError("expected '{'")
                          } else {
                            reader.rollbackToken()
                            config.discriminatorFieldName match {
                              case Some(field) =>
                                JsoniterDerivationUtils
                                  .readWithDiscriminator[A](
                                    reader,
                                    field,
                                    config.requireDiscriminatorFirst,
                                    Expr.splice(markLeaves),
                                    Expr.splice(isLeafName)
                                  )(
                                    Expr.splice(inlineFn)
                                  )
                              case None =>
                                JsoniterDerivationUtils.readWrapped[A](reader, Expr.splice(notStringOrObjectError))(
                                  Expr.splice(wrapperFn)
                                )
                            }
                          }
                        }
                      case None =>
                        Expr.quote {
                          val config = Expr.splice(dctx.config)
                          val reader = Expr.splice(dctx.reader)
                          config.discriminatorFieldName match {
                            case Some(field) =>
                              JsoniterDerivationUtils
                                .readWithDiscriminator[A](
                                  reader,
                                  field,
                                  config.requireDiscriminatorFirst,
                                  Expr.splice(markLeaves),
                                  Expr.splice(isLeafName)
                                )(
                                  Expr.splice(inlineFn)
                                )
                            case None =>
                              JsoniterDerivationUtils.readWrapped[A](reader, Expr.splice(notStringOrObjectError))(
                                Expr.splice(wrapperFn)
                              )
                          }
                        }
                    }
                }
              }
            }
      }
    }

    /** A wrapper-mode leaf decoder: the leaf's name and its decoding (of the value under the leaf's key). */
    @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
    private def deriveChildDecoder[A: DecoderCtx, ChildType: Type](
        childName: String,
        sealedClass: Option[ProductType[ChildType]]
    ): MIO[(Expr[String], Expr[JsonReader] => Expr[A])] = {
      implicit val JsonReaderT: Type[JsonReader] = CTypes.JsonReader
      val leafName = enumLeafNameExpr[A, ChildType](childName, dctx.config, dctx.evaluatedConfig)

      val baseAsLeaf: Option[ProductType[ChildType]] =
        sealedClass.filter(_ => Type[ChildType] =:= Type[A] || !hasUserCodecAsLeaf[ChildType])

      if (baseAsLeaf.isDefined)
        DecoderHandleAsCaseClassRule
          .decodeProduct[ChildType](baseAsLeaf.get)(using dctx.nest[ChildType](dctx.reader))
          .map { decodedExpr =>
            (leafName, (_: Expr[JsonReader]) => Expr.quote(Expr.splice(decodedExpr).asInstanceOf[A]))
          }
      else
        summonJsonValueCodecCached[ChildType] match {
          case Right(codecExpr) =>
            Log.info(s"Found implicit JsonValueCodec[$childName], using it") >>
              MIO.pure {
                (
                  leafName,
                  (readerExpr: Expr[JsonReader]) =>
                    Expr.quote {
                      Expr
                        .splice(codecExpr)
                        .decodeValue(Expr.splice(readerExpr), Expr.splice(codecExpr).nullValue)
                        .asInstanceOf[A]
                    }
                )
              }

          case Left(_) =>
            // Try singletonOf first — handles Enumeration values, Java enum values, case objects
            Expr.singletonOf[ChildType] match {
              case Some(singleton) =>
                Log.info(s"Using singleton for $childName") >>
                  MIO.pure {
                    (
                      leafName,
                      (readerExpr: Expr[JsonReader]) =>
                        Expr.quote {
                          // Consume the inner empty object {} written by EncoderHandleAsSingletonRule
                          JsoniterDerivationUtils.readSingletonObject(Expr.splice(readerExpr))
                          Expr.splice(singleton).asInstanceOf[A]
                        }
                    )
                  }
              case None =>
                // No singleton - derive via full rules chain
                deriveDecoderRecursively[ChildType](using dctx.nest[ChildType](dctx.reader)).flatMap { decodedExpr =>
                  dctx.getHelper[ChildType].map {
                    case Some(helper) =>
                      (
                        leafName,
                        (readerExpr: Expr[JsonReader]) =>
                          Expr.quote(Expr.splice(helper(readerExpr, dctx.config)).asInstanceOf[A])
                      )
                    case None =>
                      // No helper registered (e.g., built-in types like String, Int) — use the derived expression directly
                      (leafName, (_: Expr[JsonReader]) => Expr.quote(Expr.splice(decodedExpr).asInstanceOf[A]))
                  }
                }
            }
        }
    }

    /** An inline (discriminator-mode) leaf decoder: the leaf's name and its decoding of the rest of the object (given
      * `afterOpen`, see `JsoniterDerivationUtils.readWithDiscriminator`). Uses decodeCaseClassFieldsInline to read
      * fields from an already-opened object.
      */
    @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
    private def deriveChildDecoderInline[A: DecoderCtx, ChildType: Type](
        childName: String
    ): MIO[(Expr[String], (Expr[JsonReader], Expr[Boolean]) => Expr[A])] = {
      implicit val JsonReaderT: Type[JsonReader] = CTypes.JsonReader
      implicit val BooleanT: Type[Boolean] = CTypes.Boolean
      val leafName = enumLeafNameExpr[A, ChildType](childName, dctx.config, dctx.evaluatedConfig)

      if (hasUserCodecAsLeaf[ChildType] && !ignoresLeafCodecs(dctx.evaluatedConfig)) {
        // As in jsoniter-scala: a user-provided codec of a leaf reads the whole object (discriminator included).
        val codecExpr = summonJsonValueCodecCached[ChildType].toOption.get
        MIO.pure {
          (
            leafName,
            (readerExpr: Expr[JsonReader], _: Expr[Boolean]) =>
              Expr.quote {
                JsoniterDerivationUtils
                  .readWholeObjectWith(Expr.splice(readerExpr), Expr.splice(codecExpr))
                  .asInstanceOf[A]
              }
          )
        }
      } else
        ProductType.asLeaf[ChildType] match {
          case Some(cc) if SingletonValue.unapply(Type[ChildType]).isEmpty && dctx.evaluatedConfig.isDefined =>
            // The config is known at compile time: the leaf's fields are read by the optimized decoder (the whole read
            // loop, not a call of a runtime helper), in a cached `def` of its own so that the sealed trait's decoder
            // does not grow with the leaves (bytecode size, JIT limits).
            implicit val JsoniterConfigT: Type[JsoniterConfig] = CTypes.JsoniterConfig
            val cacheKey = s"jsoniter-inline-leaf-decode:${Type[ChildType].plainPrint}"
            val defBuilder =
              ValDefBuilder.ofDef2[JsonReader, JsoniterConfig, ChildType](s"decode_leaf_${Type[ChildType].shortName}")
            for {
              cacheState <- dctx.cache.get
              _ <-
                if (defBuilder.isBuilt(cacheState, cacheKey)) MIO.pure(())
                else
                  for {
                    _ <- dctx.cache.forwardDeclare(cacheKey, defBuilder)
                    _ <- MIO.scope {
                      runSafe(dctx.cache.buildCachedWith(cacheKey, defBuilder) { case (_, (readerExpr, configExpr)) =>
                        runSafe(
                          DecoderHandleAsCaseClassRule
                            .decodeCaseClassFieldsInline[ChildType](cc)(using
                              dctx.nest[ChildType](readerExpr).nestInCache(readerExpr, configExpr)
                            )
                            .map(_(Expr(false)))
                        )
                      })
                    }
                  } yield ()
              callerOpt <- dctx.cache.get2Ary[JsonReader, JsoniterConfig, ChildType](cacheKey)
            } yield {
              val caller = callerOpt.get
              (
                leafName,
                (readerExpr: Expr[JsonReader], _: Expr[Boolean]) =>
                  Expr.quote(Expr.splice(caller(readerExpr, dctx.config)).asInstanceOf[A])
              )
            }

          case Some(cc) if SingletonValue.unapply(Type[ChildType]).isEmpty =>
            DecoderHandleAsCaseClassRule
              .decodeCaseClassFieldsInline[ChildType](cc)(using dctx.nest[ChildType](dctx.reader))
              .map { inlineDecode =>
                (
                  leafName,
                  (_: Expr[JsonReader], afterOpenExpr: Expr[Boolean]) =>
                    Expr.quote(Expr.splice(inlineDecode(afterOpenExpr)).asInstanceOf[A])
                )
              }

          case _ =>
            Expr.singletonOf[ChildType] match {
              case Some(singleton) =>
                // Singleton in discriminator mode: skip the rest of the object (jsoniter-scala skips the content of
                // objects decoded as case objects), including the discriminator when the object was re-read.
                Log.info(s"Using singleton for inline child $childName") >>
                  MIO.pure {
                    (
                      leafName,
                      (readerExpr: Expr[JsonReader], afterOpenExpr: Expr[Boolean]) =>
                        Expr.quote {
                          JsoniterDerivationUtils.readInlineObjectWithoutFields(
                            Expr.splice(readerExpr),
                            true,
                            null.asInstanceOf[String],
                            false,
                            Expr.splice(afterOpenExpr)
                          )
                          Expr.splice(singleton).asInstanceOf[A]
                        }
                    )
                  }
              case None =>
                // Non-singleton, non-case-class: fall back to wrapper-style decoder
                deriveChildDecoder[A, ChildType](childName, None).map { case (leafName, decode) =>
                  (leafName, (readerExpr: Expr[JsonReader], _: Expr[Boolean]) => decode(readerExpr))
                }
            }
        }
    }

    private def hasUserCodecAsLeaf[ChildType: Type]: Boolean =
      SingletonValue.unapply(Type[ChildType]).isEmpty && summonJsonValueCodecCached[ChildType].isRight

    /** Derive a string-enum child decoder that returns the singleton instance directly without reading from the reader.
      * Used when all enum children are case objects and enumAsStrings is enabled.
      */
    @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
    private def deriveChildDecoderStringEnum[A: DecoderCtx, ChildType: Type](
        childName: String
    ): MIO[(Expr[String], Expr[A])] = {
      implicit val JsonReaderT: Type[JsonReader] = CTypes.JsonReader
      val leafName = enumLeafNameExpr[A, ChildType](childName, dctx.config, dctx.evaluatedConfig)

      // Try SingletonValue first — handles Enumeration values, Java enum values, case objects
      SingletonValue.unapply(Type[ChildType]) match {
        case Some(sv) =>
          Log.info(s"Using singleton for string enum child $childName") >>
            MIO.pure((leafName, Expr.quote(Expr.splice(sv.singletonExpr).asInstanceOf[A])))
        case None =>
          // Fall back to CaseClass.construct for zero-arg case classes
          CaseClass.parse[ChildType].toOption match {
            case Some(cc) if cc.primaryConstructor.totalParameters.flatten.isEmpty =>
              val constructMIO: MIO[Option[Expr[ChildType]]] =
                cc.construct[MIO](new CaseClass.ConstructField[MIO] {
                  def apply(field: Parameter): MIO[Expr[field.tpe.Underlying]] = {
                    val err = CodecDerivationError.UnexpectedParameterInSingleton(
                      Type[ChildType].prettyPrint,
                      "Unexpected parameter in singleton"
                    )
                    Log.error(err.message) >> MIO.fail(err)
                  }
                })
              constructMIO.flatMap {
                case Some(instanceExpr) =>
                  MIO.pure((leafName, Expr.quote(Expr.splice(instanceExpr).asInstanceOf[A])))
                case None =>
                  val err = CodecDerivationError.CannotConstructType(Type[ChildType].prettyPrint, isSingleton = true)
                  Log.error(err.message) >> MIO.fail(err)
              }

            case _ =>
              // Not a zero-param case class — shouldn't happen when allCaseObjects is true
              val err = CodecDerivationError.UnexpectedParameterInSingleton(
                Type[ChildType].prettyPrint,
                "Expected singleton/case object for string enum but got"
              )
              Log.error(err.message) >> MIO.fail(err)
          }
      }
    }

    /** Derive an Int-based enum-id child decoder for useScalaEnumValueId support. Matches the child's .id at runtime.
      */
    @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
    private def deriveChildDecoderEnumId[A: DecoderCtx, ChildType: Type](
        childName: String
    ): MIO[(Expr[Int], Expr[JsonReader], Expr[A]) => Expr[A]] = {
      implicit val IntT: Type[Int] = CTypes.Int
      SingletonValue.unapply(Type[ChildType]) match {
        case Some(sv) =>
          Log.info(s"Using singleton for enum-id child $childName") >>
            MIO.pure { (idExpr: Expr[Int], _: Expr[JsonReader], elseExpr: Expr[A]) =>
              Expr.quote {
                if (Expr.splice(idExpr) == JsoniterDerivationUtils.scalaEnumValueId(Expr.splice(sv.singletonExpr)))
                  Expr.splice(sv.singletonExpr).asInstanceOf[A]
                else
                  Expr.splice(elseExpr)
              }
            }
        case None =>
          MIO.pure { (_: Expr[Int], _: Expr[JsonReader], elseExpr: Expr[A]) =>
            elseExpr
          }
      }
    }
  }

}
