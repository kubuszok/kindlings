package hearth.kindlings.sconfigderivation

/** How a map key is read from the string of a HOCON object's key (object keys are always strings).
  *
  * This is the sconfig counterpart of circe's `KeyDecoder` / jsoniter-scala's `JsonKeyCodec` / kindlings-yaml's
  * `YamlKeyDecoder`: a key codec deals ONLY with the string representation of a key — never with a number, an object or
  * a collection. Maps derived by this module read their keys with the `ConfigKeyReader[K]` in scope, or with a built-in
  * / derived one: `String`, `Boolean`, `Char`, the numeric primitives, `BigInt`, `BigDecimal`, value types (`AnyVal`,
  * opaque types, refined / Iron / neotype wrappers — the smart constructor validates the key) and enums of case objects
  * (by their configured names). A key type with none of these gets a compile-time derivation error.
  */
trait ConfigKeyReader[A] { self =>

  def fromKey(key: String): Either[ConfigDecodingError, A]

  final def map[B](f: A => B): ConfigKeyReader[B] =
    ConfigKeyReader.instance(key => self.fromKey(key).map(f))

  /** A key reader that can reject the decoded value (the `Left` message becomes a `CannotConvert` failure). */
  final def emap[B](f: A => Either[String, B]): ConfigKeyReader[B] =
    ConfigKeyReader.instance(key =>
      self.fromKey(key).flatMap(a => f(a).left.map(msg => ConfigDecodingError.CannotConvert(Nil, msg)))
    )
}
object ConfigKeyReader {

  def apply[A](implicit reader: ConfigKeyReader[A]): ConfigKeyReader[A] = reader

  def instance[A](f: String => Either[ConfigDecodingError, A]): ConfigKeyReader[A] = new ConfigKeyReader[A] {
    def fromKey(key: String): Either[ConfigDecodingError, A] = f(key)
  }

  private def cannotConvert(key: String, toType: String): ConfigDecodingError =
    ConfigDecodingError.CannotConvert(Nil, s"Cannot convert '$key' to $toType")

  // The built-in key readers: the macro reads these key types directly; the instances are there to build on.
  implicit val forString: ConfigKeyReader[String] = instance(Right(_))
  implicit val forBoolean: ConfigKeyReader[Boolean] =
    instance(s => s.toBooleanOption.toRight(cannotConvert(s, "Boolean")))
  implicit val forChar: ConfigKeyReader[Char] =
    instance(s => if (s.length == 1) Right(s.charAt(0)) else Left(cannotConvert(s, "Char")))
  implicit val forByte: ConfigKeyReader[Byte] = instance(s => s.toByteOption.toRight(cannotConvert(s, "Byte")))
  implicit val forShort: ConfigKeyReader[Short] = instance(s => s.toShortOption.toRight(cannotConvert(s, "Short")))
  implicit val forInt: ConfigKeyReader[Int] = instance(s => s.toIntOption.toRight(cannotConvert(s, "Int")))
  implicit val forLong: ConfigKeyReader[Long] = instance(s => s.toLongOption.toRight(cannotConvert(s, "Long")))
  implicit val forFloat: ConfigKeyReader[Float] = instance(s => s.toFloatOption.toRight(cannotConvert(s, "Float")))
  implicit val forDouble: ConfigKeyReader[Double] = instance(s => s.toDoubleOption.toRight(cannotConvert(s, "Double")))
  implicit val forBigInt: ConfigKeyReader[BigInt] = instance { s =>
    try Right(BigInt(s))
    catch { case _: NumberFormatException => Left(cannotConvert(s, "BigInt")) }
  }
  implicit val forBigDecimal: ConfigKeyReader[BigDecimal] = instance { s =>
    try Right(BigDecimal(s))
    catch { case _: NumberFormatException => Left(cannotConvert(s, "BigDecimal")) }
  }
}

/** How a map key is written: as the string this returns (the key of a HOCON object). See [[ConfigKeyReader]] for which
  * key types have a built-in / derived `ConfigKeyWriter`.
  */
trait ConfigKeyWriter[A] { self =>

  def toKey(key: A): String

  final def contramap[B](f: B => A): ConfigKeyWriter[B] =
    ConfigKeyWriter.instance(b => self.toKey(f(b)))
}
object ConfigKeyWriter {

  def apply[A](implicit writer: ConfigKeyWriter[A]): ConfigKeyWriter[A] = writer

  def instance[A](f: A => String): ConfigKeyWriter[A] = new ConfigKeyWriter[A] {
    def toKey(key: A): String = f(key)
  }

  // The built-in key writers: the macro writes these key types directly; the instances are there to build on.
  implicit val forString: ConfigKeyWriter[String] = instance(identity)
  implicit val forBoolean: ConfigKeyWriter[Boolean] = instance(_.toString)
  implicit val forChar: ConfigKeyWriter[Char] = instance(_.toString)
  implicit val forByte: ConfigKeyWriter[Byte] = instance(_.toString)
  implicit val forShort: ConfigKeyWriter[Short] = instance(_.toString)
  implicit val forInt: ConfigKeyWriter[Int] = instance(_.toString)
  implicit val forLong: ConfigKeyWriter[Long] = instance(_.toString)
  implicit val forFloat: ConfigKeyWriter[Float] = instance(_.toString)
  implicit val forDouble: ConfigKeyWriter[Double] = instance(_.toString)
  implicit val forBigInt: ConfigKeyWriter[BigInt] = instance(_.toString)
  implicit val forBigDecimal: ConfigKeyWriter[BigDecimal] = instance(_.toString)
}
