package hearth.kindlings.pureconfigderivation

import pureconfig.error.{CannotConvert, ConfigReaderFailures, ConvertFailure}

/** How a map key is read from the string of a HOCON object's key (object keys are always strings).
  *
  * This is the pureconfig counterpart of circe's `KeyDecoder` / jsoniter-scala's `JsonKeyCodec` / kindlings-yaml's
  * `YamlKeyDecoder` / kindlings-sconfig's `ConfigKeyReader`: a key codec deals ONLY with the string representation of a
  * key — never with a number, an object or a collection. Maps derived by this module read their keys with the
  * `KindlingsConfigKeyReader[K]` in scope, or with a built-in / derived one: `String`, `Boolean`, `Char`, the numeric
  * primitives, `BigInt`, `BigDecimal`, value types (`AnyVal`, opaque types, refined / Iron / neotype wrappers — the
  * smart constructor validates the key) and enums of case objects (by their configured names). A key type with none of
  * these gets a compile-time derivation error.
  *
  * The returned failures carry no path or origin: the derived map reader reports them under the key they failed for.
  */
trait KindlingsConfigKeyReader[A] { self =>

  def fromKey(key: String): Either[ConfigReaderFailures, A]

  final def map[B](f: A => B): KindlingsConfigKeyReader[B] =
    KindlingsConfigKeyReader.instance(key => self.fromKey(key).map(f))

  /** A key reader that can reject the decoded value (the `Left` message becomes a `CannotConvert` failure). */
  final def emap[B](f: A => Either[String, B]): KindlingsConfigKeyReader[B] =
    KindlingsConfigKeyReader.instance(key =>
      self
        .fromKey(key)
        .flatMap(a => f(a).left.map(msg => KindlingsConfigKeyReader.cannotConvert(key, "validated type", msg)))
    )
}
object KindlingsConfigKeyReader {

  def apply[A](implicit reader: KindlingsConfigKeyReader[A]): KindlingsConfigKeyReader[A] = reader

  def instance[A](f: String => Either[ConfigReaderFailures, A]): KindlingsConfigKeyReader[A] =
    new KindlingsConfigKeyReader[A] {
      def fromKey(key: String): Either[ConfigReaderFailures, A] = f(key)
    }

  private[pureconfigderivation] def cannotConvert(
      key: String,
      toType: String,
      because: String = ""
  ): ConfigReaderFailures =
    ConfigReaderFailures(ConvertFailure(CannotConvert(key, toType, because), None, ""))

  // The built-in key readers: the macro reads these key types directly; the instances are there to build on.
  implicit val forString: KindlingsConfigKeyReader[String] = instance(Right(_))
  implicit val forBoolean: KindlingsConfigKeyReader[Boolean] =
    instance(s => s.toBooleanOption.toRight(cannotConvert(s, "Boolean")))
  implicit val forChar: KindlingsConfigKeyReader[Char] =
    instance(s => if (s.length == 1) Right(s.charAt(0)) else Left(cannotConvert(s, "Char")))
  implicit val forByte: KindlingsConfigKeyReader[Byte] =
    instance(s => s.toByteOption.toRight(cannotConvert(s, "Byte")))
  implicit val forShort: KindlingsConfigKeyReader[Short] =
    instance(s => s.toShortOption.toRight(cannotConvert(s, "Short")))
  implicit val forInt: KindlingsConfigKeyReader[Int] =
    instance(s => s.toIntOption.toRight(cannotConvert(s, "Int")))
  implicit val forLong: KindlingsConfigKeyReader[Long] =
    instance(s => s.toLongOption.toRight(cannotConvert(s, "Long")))
  implicit val forFloat: KindlingsConfigKeyReader[Float] =
    instance(s => s.toFloatOption.toRight(cannotConvert(s, "Float")))
  implicit val forDouble: KindlingsConfigKeyReader[Double] =
    instance(s => s.toDoubleOption.toRight(cannotConvert(s, "Double")))
  implicit val forBigInt: KindlingsConfigKeyReader[BigInt] = instance { s =>
    try Right(BigInt(s))
    catch { case _: NumberFormatException => Left(cannotConvert(s, "BigInt")) }
  }
  implicit val forBigDecimal: KindlingsConfigKeyReader[BigDecimal] = instance { s =>
    try Right(BigDecimal(s))
    catch { case _: NumberFormatException => Left(cannotConvert(s, "BigDecimal")) }
  }
}

/** How a map key is written: as the string this returns (the key of a HOCON object). See [[KindlingsConfigKeyReader]]
  * for which key types have a built-in / derived `KindlingsConfigKeyWriter`.
  */
trait KindlingsConfigKeyWriter[A] { self =>

  def toKey(key: A): String

  final def contramap[B](f: B => A): KindlingsConfigKeyWriter[B] =
    KindlingsConfigKeyWriter.instance(b => self.toKey(f(b)))
}
object KindlingsConfigKeyWriter {

  def apply[A](implicit writer: KindlingsConfigKeyWriter[A]): KindlingsConfigKeyWriter[A] = writer

  def instance[A](f: A => String): KindlingsConfigKeyWriter[A] = new KindlingsConfigKeyWriter[A] {
    def toKey(key: A): String = f(key)
  }

  // The built-in key writers: the macro writes these key types directly; the instances are there to build on.
  implicit val forString: KindlingsConfigKeyWriter[String] = instance(identity)
  implicit val forBoolean: KindlingsConfigKeyWriter[Boolean] = instance(_.toString)
  implicit val forChar: KindlingsConfigKeyWriter[Char] = instance(_.toString)
  implicit val forByte: KindlingsConfigKeyWriter[Byte] = instance(_.toString)
  implicit val forShort: KindlingsConfigKeyWriter[Short] = instance(_.toString)
  implicit val forInt: KindlingsConfigKeyWriter[Int] = instance(_.toString)
  implicit val forLong: KindlingsConfigKeyWriter[Long] = instance(_.toString)
  implicit val forFloat: KindlingsConfigKeyWriter[Float] = instance(_.toString)
  implicit val forDouble: KindlingsConfigKeyWriter[Double] = instance(_.toString)
  implicit val forBigInt: KindlingsConfigKeyWriter[BigInt] = instance(_.toString)
  implicit val forBigDecimal: KindlingsConfigKeyWriter[BigDecimal] = instance(_.toString)
}
