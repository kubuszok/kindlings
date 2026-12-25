package hearth.kindlings.jsoniterderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.jsoniterderivation.JsoniterConfig
import hearth.kindlings.jsoniterderivation.internal.runtime.JsoniterDerivationUtils
import com.github.plokhotnyuk.jsoniter_scala.core.JsonReader

trait DecoderHandleAsBuiltInRuleImpl {
  this: CodecMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  object DecoderHandleAsBuiltInRule extends DecoderDerivationRule("handle as built-in type") {

    def apply[A: DecoderCtx]: MIO[Rule.Applicability[Expr[A]]] =
      Log.info(s"Attempting to handle ${Type[A].prettyPrint} as a built-in type") >> {
        // `T | Null` (Scala 3) is `=:=` to a reference `T`: handled by the Option rule (null or a `T`)
        if (nullableUnionUnderlying[A].isDefined)
          MIO.pure(Rule.yielded(s"${Type[A].prettyPrint} is a nullable union type"))
        else {
          val reader = dctx.reader

          // Numbers and booleans are read from JSON strings with `@stringified` / `isStringified` (as in jsoniter-scala),
          // decided at compile time when possible.
          def stringifiedOnly(plain: Expr[A], fromString: Expr[A]): Expr[A] = dctx.stringifiedMode match {
            case Some(true)  => fromString
            case Some(false) => plain
            case None        =>
              Expr.quote(if (Expr.splice(dctx.config).isStringified) Expr.splice(fromString) else Expr.splice(plain))
          }
          // `allowStringifiedNumbers`: a JSON string or a JSON number, whatever comes (as jsoniter-scala).
          def eitherNotation(plain: Expr[A], fromString: Expr[A]): Expr[A] = Expr.quote {
            if (JsoniterDerivationUtils.isNextStringToken(Expr.splice(reader))) Expr.splice(fromString)
            else Expr.splice(plain)
          }
          def stringifiable(plain: Expr[A], fromString: Expr[A]): Some[Expr[A]] = Some(
            dctx.evaluatedConfig.map(_.allowStringifiedNumbers) match {
              case Some(true)  => eitherNotation(plain, fromString)
              case Some(false) => stringifiedOnly(plain, fromString)
              case None        =>
                Expr.quote {
                  if (Expr.splice(dctx.config).allowStringifiedNumbers) Expr.splice(eitherNotation(plain, fromString))
                  else Expr.splice(stringifiedOnly(plain, fromString))
                }
            }
          )
          // Booleans are stringified like numbers, but `allowStringifiedNumbers` does not apply to them.
          def stringifiableBoolean(plain: Expr[A], fromString: Expr[A]): Some[Expr[A]] =
            Some(stringifiedOnly(plain, fromString))
          // `Byte`/`Short`/`Int`/`Long`/`BigInt`: with `allowDecimalNotationForIntegers` read by a runtime helper as any
          // number (a rare option, so the helper also handles `allowStringifiedNumbers` and `isStringified`).
          def integral(plain: Expr[A], fromString: Expr[A])(
              viaConfig: (Expr[JsonReader], Expr[Boolean], Expr[JsoniterConfig]) => Expr[A]
          ): Some[Expr[A]] = {
            val usual = stringifiable(plain, fromString).value
            lazy val lenient = viaConfig(reader, dctx.stringifiedExpr, dctx.config)
            Some(dctx.evaluatedConfig.map(_.allowDecimalNotationForIntegers) match {
              case Some(false) => usual
              case Some(true)  => lenient
              case None        =>
                Expr.quote {
                  if (Expr.splice(dctx.config).allowDecimalNotationForIntegers) Expr.splice(lenient)
                  else Expr.splice(usual)
                }
            })
          }

          // Bit set values are read as `Int`s, so the number options apply to them (as in jsoniter-scala).
          val numberOptionsOff =
            dctx.evaluatedConfig.exists(c => !c.allowStringifiedNumbers && !c.allowDecimalNotationForIntegers)

          val result: Option[Expr[A]] =
            if (Type[A] =:= Type.of[Int])
              integral(
                Expr.quote(Expr.splice(reader).readInt().asInstanceOf[A]),
                Expr.quote(Expr.splice(reader).readStringAsInt().asInstanceOf[A])
              )((r, stringified, config) =>
                Expr.quote(
                  JsoniterDerivationUtils
                    .readIntValue(Expr.splice(r), Expr.splice(stringified), Expr.splice(config))
                    .asInstanceOf[A]
                )
              )
            else if (Type[A] =:= Type.of[Long])
              integral(
                Expr.quote(Expr.splice(reader).readLong().asInstanceOf[A]),
                Expr.quote(Expr.splice(reader).readStringAsLong().asInstanceOf[A])
              )((r, stringified, config) =>
                Expr.quote(
                  JsoniterDerivationUtils
                    .readLongValue(Expr.splice(r), Expr.splice(stringified), Expr.splice(config))
                    .asInstanceOf[A]
                )
              )
            else if (Type[A] =:= Type.of[Double])
              stringifiable(
                Expr.quote(Expr.splice(reader).readDouble().asInstanceOf[A]),
                Expr.quote(Expr.splice(reader).readStringAsDouble().asInstanceOf[A])
              )
            else if (Type[A] =:= Type.of[Float])
              stringifiable(
                Expr.quote(Expr.splice(reader).readFloat().asInstanceOf[A]),
                Expr.quote(Expr.splice(reader).readStringAsFloat().asInstanceOf[A])
              )
            else if (Type[A] =:= Type.of[Boolean])
              stringifiableBoolean(
                Expr.quote(Expr.splice(reader).readBoolean().asInstanceOf[A]),
                Expr.quote(Expr.splice(reader).readStringAsBoolean().asInstanceOf[A])
              )
            else if (Type[A] =:= Type.of[String])
              Some(Expr.quote(Expr.splice(reader).readString(null.asInstanceOf[String]).asInstanceOf[A]))
            else if (Type[A] =:= Type.of[Byte])
              integral(
                Expr.quote(Expr.splice(reader).readByte().asInstanceOf[A]),
                Expr.quote(Expr.splice(reader).readStringAsByte().asInstanceOf[A])
              )((r, stringified, config) =>
                Expr.quote(
                  JsoniterDerivationUtils
                    .readByteValue(Expr.splice(r), Expr.splice(stringified), Expr.splice(config))
                    .asInstanceOf[A]
                )
              )
            else if (Type[A] =:= Type.of[Short])
              integral(
                Expr.quote(Expr.splice(reader).readShort().asInstanceOf[A]),
                Expr.quote(Expr.splice(reader).readStringAsShort().asInstanceOf[A])
              )((r, stringified, config) =>
                Expr.quote(
                  JsoniterDerivationUtils
                    .readShortValue(Expr.splice(r), Expr.splice(stringified), Expr.splice(config))
                    .asInstanceOf[A]
                )
              )
            else if (Type[A] =:= Type.of[Char])
              Some(Expr.quote(Expr.splice(reader).readChar().asInstanceOf[A]))
            else if (Type[A] =:= Type.of[BigDecimal])
              // As in jsoniter-scala: rounded to `bigDecimalPrecision`, scale and digits limited by the reader.
              Some(dctx.evaluatedConfig match {
                case Some(c) =>
                  val mc = Expr.quote(JsoniterDerivationUtils.mathContext(Expr.splice(Expr(c.bigDecimalPrecision))))
                  stringifiable(
                    Expr.quote {
                      Expr
                        .splice(reader)
                        .readBigDecimal(
                          null.asInstanceOf[BigDecimal],
                          Expr.splice(mc),
                          Expr.splice(Expr(c.bigDecimalScaleLimit)),
                          Expr.splice(Expr(c.bigDecimalDigitsLimit))
                        )
                        .asInstanceOf[A]
                    },
                    Expr.quote {
                      Expr
                        .splice(reader)
                        .readStringAsBigDecimal(
                          null.asInstanceOf[BigDecimal],
                          Expr.splice(mc),
                          Expr.splice(Expr(c.bigDecimalScaleLimit)),
                          Expr.splice(Expr(c.bigDecimalDigitsLimit))
                        )
                        .asInstanceOf[A]
                    }
                  ).value
                case None =>
                  val config = dctx.config
                  stringifiable(
                    Expr.quote {
                      val c = Expr.splice(config)
                      Expr
                        .splice(reader)
                        .readBigDecimal(
                          null.asInstanceOf[BigDecimal],
                          JsoniterDerivationUtils.mathContext(c.bigDecimalPrecision),
                          c.bigDecimalScaleLimit,
                          c.bigDecimalDigitsLimit
                        )
                        .asInstanceOf[A]
                    },
                    Expr.quote {
                      val c = Expr.splice(config)
                      Expr
                        .splice(reader)
                        .readStringAsBigDecimal(
                          null.asInstanceOf[BigDecimal],
                          JsoniterDerivationUtils.mathContext(c.bigDecimalPrecision),
                          c.bigDecimalScaleLimit,
                          c.bigDecimalDigitsLimit
                        )
                        .asInstanceOf[A]
                    }
                  ).value
              })
            else if (Type[A] =:= Type.of[BigInt])
              integral(
                Expr.quote {
                  Expr
                    .splice(reader)
                    .readBigInt(null.asInstanceOf[BigInt], Expr.splice(dctx.config).bigIntDigitsLimit)
                    .asInstanceOf[A]
                },
                Expr.quote {
                  Expr
                    .splice(reader)
                    .readStringAsBigInt(null.asInstanceOf[BigInt], Expr.splice(dctx.config).bigIntDigitsLimit)
                    .asInstanceOf[A]
                }
              )((r, stringified, config) =>
                Expr.quote(
                  JsoniterDerivationUtils
                    .readBigIntValue(Expr.splice(r), Expr.splice(stringified), Expr.splice(config))
                    .asInstanceOf[A]
                )
              )
            else if (Type[A] =:= CTypes.Instant)
              Some(Expr.quote(Expr.splice(reader).readInstant(null.asInstanceOf[java.time.Instant]).asInstanceOf[A]))
            else if (Type[A] =:= CTypes.LocalDate)
              Some(
                Expr.quote(Expr.splice(reader).readLocalDate(null.asInstanceOf[java.time.LocalDate]).asInstanceOf[A])
              )
            else if (Type[A] =:= CTypes.LocalTime)
              Some(
                Expr.quote(Expr.splice(reader).readLocalTime(null.asInstanceOf[java.time.LocalTime]).asInstanceOf[A])
              )
            else if (Type[A] =:= CTypes.LocalDateTime)
              Some(
                Expr.quote(
                  Expr.splice(reader).readLocalDateTime(null.asInstanceOf[java.time.LocalDateTime]).asInstanceOf[A]
                )
              )
            else if (Type[A] =:= CTypes.OffsetDateTime)
              Some(
                Expr.quote(
                  Expr.splice(reader).readOffsetDateTime(null.asInstanceOf[java.time.OffsetDateTime]).asInstanceOf[A]
                )
              )
            else if (Type[A] =:= CTypes.ZonedDateTime)
              Some(
                Expr.quote(
                  Expr.splice(reader).readZonedDateTime(null.asInstanceOf[java.time.ZonedDateTime]).asInstanceOf[A]
                )
              )
            else if (Type[A] =:= CTypes.Duration)
              Some(Expr.quote(Expr.splice(reader).readDuration(null.asInstanceOf[java.time.Duration]).asInstanceOf[A]))
            else if (Type[A] =:= CTypes.MonthDay)
              Some(Expr.quote(Expr.splice(reader).readMonthDay(null.asInstanceOf[java.time.MonthDay]).asInstanceOf[A]))
            else if (Type[A] =:= CTypes.OffsetTime)
              Some(
                Expr.quote(Expr.splice(reader).readOffsetTime(null.asInstanceOf[java.time.OffsetTime]).asInstanceOf[A])
              )
            else if (Type[A] =:= CTypes.Period)
              Some(Expr.quote(Expr.splice(reader).readPeriod(null.asInstanceOf[java.time.Period]).asInstanceOf[A]))
            else if (Type[A] =:= CTypes.Year)
              Some(Expr.quote(Expr.splice(reader).readYear(null.asInstanceOf[java.time.Year]).asInstanceOf[A]))
            else if (Type[A] =:= CTypes.YearMonth)
              Some(
                Expr.quote(Expr.splice(reader).readYearMonth(null.asInstanceOf[java.time.YearMonth]).asInstanceOf[A])
              )
            else if (Type[A] =:= CTypes.ZoneId)
              Some(Expr.quote(Expr.splice(reader).readZoneId(null.asInstanceOf[java.time.ZoneId]).asInstanceOf[A]))
            else if (Type[A] =:= CTypes.ZoneOffset)
              Some(
                Expr.quote(Expr.splice(reader).readZoneOffset(null.asInstanceOf[java.time.ZoneOffset]).asInstanceOf[A])
              )
            else if (Type[A] =:= CTypes.UUID)
              Some(Expr.quote(Expr.splice(reader).readUUID(null.asInstanceOf[java.util.UUID]).asInstanceOf[A]))
            else if (Type[A] =:= Type.of[Unit])
              Some(Expr.quote {
                JsoniterDerivationUtils.readUnit(Expr.splice(reader))
                ().asInstanceOf[A]
              })
            // Java boxed primitives — decode as the underlying primitive, then box
            else if (Type[A] =:= CTypes.JavaByte)
              integral(
                Expr.quote(java.lang.Byte.valueOf(Expr.splice(reader).readByte()).asInstanceOf[A]),
                Expr.quote(java.lang.Byte.valueOf(Expr.splice(reader).readStringAsByte()).asInstanceOf[A])
              )((r, stringified, config) =>
                Expr.quote(
                  java.lang.Byte
                    .valueOf(
                      JsoniterDerivationUtils
                        .readByteValue(Expr.splice(r), Expr.splice(stringified), Expr.splice(config))
                    )
                    .asInstanceOf[A]
                )
              )
            else if (Type[A] =:= CTypes.JavaShort)
              integral(
                Expr.quote(java.lang.Short.valueOf(Expr.splice(reader).readShort()).asInstanceOf[A]),
                Expr.quote(java.lang.Short.valueOf(Expr.splice(reader).readStringAsShort()).asInstanceOf[A])
              )((r, stringified, config) =>
                Expr.quote(
                  java.lang.Short
                    .valueOf(
                      JsoniterDerivationUtils
                        .readShortValue(Expr.splice(r), Expr.splice(stringified), Expr.splice(config))
                    )
                    .asInstanceOf[A]
                )
              )
            else if (Type[A] =:= CTypes.JavaInteger)
              integral(
                Expr.quote(java.lang.Integer.valueOf(Expr.splice(reader).readInt()).asInstanceOf[A]),
                Expr.quote(java.lang.Integer.valueOf(Expr.splice(reader).readStringAsInt()).asInstanceOf[A])
              )((r, stringified, config) =>
                Expr.quote(
                  java.lang.Integer
                    .valueOf(
                      JsoniterDerivationUtils
                        .readIntValue(Expr.splice(r), Expr.splice(stringified), Expr.splice(config))
                    )
                    .asInstanceOf[A]
                )
              )
            else if (Type[A] =:= CTypes.JavaLong)
              integral(
                Expr.quote(java.lang.Long.valueOf(Expr.splice(reader).readLong()).asInstanceOf[A]),
                Expr.quote(java.lang.Long.valueOf(Expr.splice(reader).readStringAsLong()).asInstanceOf[A])
              )((r, stringified, config) =>
                Expr.quote(
                  java.lang.Long
                    .valueOf(
                      JsoniterDerivationUtils
                        .readLongValue(Expr.splice(r), Expr.splice(stringified), Expr.splice(config))
                    )
                    .asInstanceOf[A]
                )
              )
            else if (Type[A] =:= CTypes.JavaFloat)
              stringifiable(
                Expr.quote(java.lang.Float.valueOf(Expr.splice(reader).readFloat()).asInstanceOf[A]),
                Expr.quote(java.lang.Float.valueOf(Expr.splice(reader).readStringAsFloat()).asInstanceOf[A])
              )
            else if (Type[A] =:= CTypes.JavaDouble)
              stringifiable(
                Expr.quote(java.lang.Double.valueOf(Expr.splice(reader).readDouble()).asInstanceOf[A]),
                Expr.quote(java.lang.Double.valueOf(Expr.splice(reader).readStringAsDouble()).asInstanceOf[A])
              )
            else if (Type[A] =:= CTypes.JavaBoolean)
              stringifiableBoolean(
                Expr.quote(java.lang.Boolean.valueOf(Expr.splice(reader).readBoolean()).asInstanceOf[A]),
                Expr.quote(java.lang.Boolean.valueOf(Expr.splice(reader).readStringAsBoolean()).asInstanceOf[A])
              )
            else if (Type[A] =:= CTypes.JavaCharacter)
              Some(Expr.quote(java.lang.Character.valueOf(Expr.splice(reader).readChar()).asInstanceOf[A]))
            // BitSet types — decode from JSON array of ints
            else if (Type[A] =:= CTypes.ImmutableBitSet)
              Some(
                if (numberOptionsOff) Expr.quote {
                  JsoniterDerivationUtils
                    .readImmutableBitSet(
                      Expr.splice(reader),
                      Expr.splice(dctx.config).bitSetValueLimit,
                      Expr.splice(dctx.stringifiedExpr)
                    )
                    .asInstanceOf[A]
                }
                else
                  Expr.quote {
                    JsoniterDerivationUtils
                      .readImmutableBitSet(
                        Expr.splice(reader),
                        Expr.splice(dctx.stringifiedExpr),
                        Expr.splice(dctx.config)
                      )
                      .asInstanceOf[A]
                  }
              )
            else if (Type[A] =:= CTypes.MutableBitSet)
              Some(
                if (numberOptionsOff) Expr.quote {
                  JsoniterDerivationUtils
                    .readMutableBitSet(
                      Expr.splice(reader),
                      Expr.splice(dctx.config).bitSetValueLimit,
                      Expr.splice(dctx.stringifiedExpr)
                    )
                    .asInstanceOf[A]
                }
                else
                  Expr.quote {
                    JsoniterDerivationUtils
                      .readMutableBitSet(
                        Expr.splice(reader),
                        Expr.splice(dctx.stringifiedExpr),
                        Expr.splice(dctx.config)
                      )
                      .asInstanceOf[A]
                  }
              )
            else if (Type[A] =:= CTypes.CollectionBitSet)
              Some(
                if (numberOptionsOff) Expr.quote {
                  JsoniterDerivationUtils
                    .readImmutableBitSet(
                      Expr.splice(reader),
                      Expr.splice(dctx.config).bitSetValueLimit,
                      Expr.splice(dctx.stringifiedExpr)
                    )
                    .asInstanceOf[A]
                }
                else
                  Expr.quote {
                    JsoniterDerivationUtils
                      .readImmutableBitSet(
                        Expr.splice(reader),
                        Expr.splice(dctx.stringifiedExpr),
                        Expr.splice(dctx.config)
                      )
                      .asInstanceOf[A]
                  }
              )
            else
              None

          val isBitSet = Type[A] =:= CTypes.ImmutableBitSet || Type[A] =:= CTypes.MutableBitSet ||
            Type[A] =:= CTypes.CollectionBitSet
          MIO.pure(result match {
            case Some(expr) if isBitSet =>
              DecoderHandleAsCollectionRule.rejectingNullUnlessAllowed(
                Rule.matched(expr),
                acceptsNull = true,
                isMap = false
              )
            case Some(expr) => Rule.matched(expr)
            case None       => Rule.yielded(s"The type ${Type[A].prettyPrint} is not a built-in type")
          })
        }
      }
  }

}
