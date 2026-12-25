package hearth.kindlings.jsoniterderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.jsoniterderivation.JsoniterConfig
import hearth.kindlings.jsoniterderivation.internal.runtime.JsoniterDerivationUtils
import com.github.plokhotnyuk.jsoniter_scala.core.JsonReader

trait DecoderHandleAsLiteralTypeRuleImpl {
  this: CodecMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  object DecoderHandleAsLiteralTypeRule extends DecoderDerivationRule("handle as literal type when possible") {

    def apply[A: DecoderCtx]: MIO[Rule.Applicability[Expr[A]]] =
      Log.info(s"Attempting to handle ${Type[A].prettyPrint} as a literal type") >> {
        extractLiteralDecoder[A] match {
          case Some(expr) => MIO.pure(Rule.matched(expr))
          case None       => MIO.pure(Rule.yielded(s"The type ${Type[A].prettyPrint} is not a literal type"))
        }
      }

    /** Reads a literal value and checks it, with jsoniter-scala's `expected value: 2` / `expected value: "VVV"` errors.
      * Numbers and booleans are read from JSON strings with `@stringified` / `isStringified`.
      */
    private def decodeLiteral[A: DecoderCtx, U](
        codec: TypeCodec[U],
        read: Expr[JsonReader] => Expr[U],
        readFromString: Option[Expr[JsonReader] => Expr[U]],
        quoted: Boolean,
        number: NumberKind[U] = NotANumber[U]()
    )(implicit exprCodec: ExprCodec[U], ut: Type[U]): Option[Expr[A]] =
      codec.fromType(Type[A]).map { e =>
        val constant: U = e.value
        def check(readExpr: Expr[U], msg: String): Expr[A] = Expr.quote {
          val actual = Expr.splice(readExpr)
          if (actual != Expr.splice(Expr(constant))) Expr.splice(dctx.reader).decodeError(Expr.splice(Expr(msg)))
          actual.asInstanceOf[A]
        }
        // As jsoniter-scala, the number options (`allowStringifiedNumbers`, `allowDecimalNotationForIntegers`) apply to
        // the values of numeric literal types too; the error message still follows `isStringified`.
        def readNumber(stringified: Boolean): Expr[U] = {
          val usual = if (stringified) readFromString.get(dctx.reader) else read(dctx.reader)
          if (dctx.evaluatedConfig.exists(c => !c.allowStringifiedNumbers && !c.allowDecimalNotationForIntegers)) usual
          else
            number match {
              case Integral(viaConfig) =>
                @scala.annotation.nowarn("msg=is never used|unused local definition")
                implicit val BooleanT: Type[Boolean] = CTypes.Boolean
                viaConfig(dctx.reader, Expr(stringified), dctx.config)
              case Fractional() =>
                val fromString = readFromString.get(dctx.reader)
                val plain = read(dctx.reader)
                Expr.quote {
                  if (Expr.splice(dctx.config).allowStringifiedNumbers) {
                    if (JsoniterDerivationUtils.isNextStringToken(Expr.splice(dctx.reader))) Expr.splice(fromString)
                    else Expr.splice(plain)
                  } else Expr.splice(usual)
                }
              case NotANumber() => usual
            }
        }
        val plainMsg = if (quoted) s"expected value: \"$constant\"" else s"expected value: $constant"
        val plain = check(readNumber(stringified = false), plainMsg)
        readFromString match {
          case None    => plain
          case Some(_) =>
            val stringified = check(readNumber(stringified = true), s"expected value: \"$constant\"")
            dctx.stringifiedMode match {
              case Some(true)  => stringified
              case Some(false) => plain
              case None        =>
                Expr.quote(if (Expr.splice(dctx.config).isStringified) Expr.splice(stringified) else Expr.splice(plain))
            }
        }
      }

    sealed private trait NumberKind[U]
    final private case class NotANumber[U]() extends NumberKind[U]
    final private case class Fractional[U]() extends NumberKind[U]
    final private case class Integral[U](viaConfig: (Expr[JsonReader], Expr[Boolean], Expr[JsoniterConfig]) => Expr[U])
        extends NumberKind[U]

    private def extractLiteralDecoder[A: DecoderCtx]: Option[Expr[A]] = {
      implicit val StringT: Type[String] = CTypes.String
      implicit val IntT: Type[Int] = CTypes.Int
      implicit val LongT: Type[Long] = CTypes.Long
      implicit val DoubleT: Type[Double] = CTypes.Double
      implicit val FloatT: Type[Float] = CTypes.Float
      implicit val ShortT: Type[Short] = CTypes.Short
      implicit val ByteT: Type[Byte] = CTypes.Byte
      implicit val BooleanT: Type[Boolean] = CTypes.Boolean
      implicit val CharT: Type[Char] = CTypes.Char
      decodeLiteral(
        Type.StringCodec,
        r => Expr.quote(Expr.splice(r).readString(null.asInstanceOf[String])),
        None,
        quoted = true
      )
        .orElse(decodeLiteral(Type.CharCodec, r => Expr.quote(Expr.splice(r).readChar()), None, quoted = true))
        .orElse(
          decodeLiteral(
            Type.IntCodec,
            r => Expr.quote(Expr.splice(r).readInt()),
            Some((r: Expr[JsonReader]) => Expr.quote(Expr.splice(r).readStringAsInt())),
            quoted = false,
            Integral[Int]((r, stringified, config) =>
              Expr.quote(
                JsoniterDerivationUtils.readIntValue(Expr.splice(r), Expr.splice(stringified), Expr.splice(config))
              )
            )
          )
        )
        .orElse(
          decodeLiteral(
            Type.LongCodec,
            r => Expr.quote(Expr.splice(r).readLong()),
            Some((r: Expr[JsonReader]) => Expr.quote(Expr.splice(r).readStringAsLong())),
            quoted = false,
            Integral[Long]((r, stringified, config) =>
              Expr.quote(
                JsoniterDerivationUtils.readLongValue(Expr.splice(r), Expr.splice(stringified), Expr.splice(config))
              )
            )
          )
        )
        .orElse(
          decodeLiteral(
            Type.BooleanCodec,
            r => Expr.quote(Expr.splice(r).readBoolean()),
            Some((r: Expr[JsonReader]) => Expr.quote(Expr.splice(r).readStringAsBoolean())),
            quoted = false
          )
        )
        .orElse(
          decodeLiteral(
            Type.DoubleCodec,
            r => Expr.quote(Expr.splice(r).readDouble()),
            Some((r: Expr[JsonReader]) => Expr.quote(Expr.splice(r).readStringAsDouble())),
            quoted = false,
            Fractional[Double]()
          )
        )
        .orElse(
          decodeLiteral(
            Type.FloatCodec,
            r => Expr.quote(Expr.splice(r).readFloat()),
            Some((r: Expr[JsonReader]) => Expr.quote(Expr.splice(r).readStringAsFloat())),
            quoted = false,
            Fractional[Float]()
          )
        )
        .orElse(
          decodeLiteral(
            Type.ShortCodec,
            r => Expr.quote(Expr.splice(r).readShort()),
            Some((r: Expr[JsonReader]) => Expr.quote(Expr.splice(r).readStringAsShort())),
            quoted = false,
            Integral[Short]((r, stringified, config) =>
              Expr.quote(
                JsoniterDerivationUtils.readShortValue(Expr.splice(r), Expr.splice(stringified), Expr.splice(config))
              )
            )
          )
        )
        .orElse(
          decodeLiteral(
            Type.ByteCodec,
            r => Expr.quote(Expr.splice(r).readByte()),
            Some((r: Expr[JsonReader]) => Expr.quote(Expr.splice(r).readStringAsByte())),
            quoted = false,
            Integral[Byte]((r, stringified, config) =>
              Expr.quote(
                JsoniterDerivationUtils.readByteValue(Expr.splice(r), Expr.splice(stringified), Expr.splice(config))
              )
            )
          )
        )
    }
  }
}
