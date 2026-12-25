package hearth.kindlings.jsoniterderivation.internal.runtime

import com.github.plokhotnyuk.jsoniter_scala.core.{JsonKeyCodec, JsonReader, JsonValueCodec, JsonWriter}
import hearth.kindlings.jsoniterderivation.{JsoniterConfig, KindlingsJsonCodec}

object JsoniterDerivationUtils {

  def jsonCodec[A](
      valueCodec: JsonValueCodec[A],
      keyCodec: JsonKeyCodec[A]
  ): KindlingsJsonCodec[A] = new KindlingsJsonCodec[A] {
    def nullValue: A = valueCodec.nullValue
    def decodeValue(in: JsonReader, default: A): A = valueCodec.decodeValue(in, default)
    def encodeValue(x: A, out: JsonWriter): Unit = valueCodec.encodeValue(x, out)
    def decodeKey(in: JsonReader): A = keyCodec.decodeKey(in)
    def encodeKey(x: A, out: JsonWriter): Unit = keyCodec.encodeKey(x, out)
  }

  /** The JSON object key `keyCodec` writes for `key` (for schemas of maps keyed by a type with a `JsonKeyCodec`). */
  def keyToString[K](keyCodec: JsonKeyCodec[K], key: K): String =
    com.github.plokhotnyuk.jsoniter_scala.core.readFromString(
      com.github.plokhotnyuk.jsoniter_scala.core.writeToString(key)(new JsonValueCodec[K] {
        def nullValue: K = null.asInstanceOf[K]
        def decodeValue(in: JsonReader, default: K): K = in.decodeError("write-only codec")
        def encodeValue(x: K, out: JsonWriter): Unit = {
          out.writeObjectStart()
          keyCodec.encodeKey(x, out)
          out.writeNull()
          out.writeObjectEnd()
        }
      })
    )(KeyAsStringCodec)

  /** Reads the first key of a JSON object (see [[keyToString]]). */
  private object KeyAsStringCodec extends JsonValueCodec[String] {
    def nullValue: String = null
    def decodeValue(in: JsonReader, default: String): String = {
      if (!in.isNextToken('{')) in.decodeError("expected '{'")
      val key = in.readKeyAsString()
      in.skip()
      if (!in.isNextToken('}')) in.decodeError("expected '}'")
      key
    }
    def encodeValue(x: String, out: JsonWriter): Unit = out.writeVal(x)
  }

  // --- Encoder helpers ---

  def writeArray[A](out: JsonWriter, items: Iterable[A], encodeItem: A => Unit): Unit = {
    out.writeArrayStart()
    val iter = items.iterator
    while (iter.hasNext) encodeItem(iter.next())
    out.writeArrayEnd()
  }

  def writeMap[P, V](
      out: JsonWriter,
      pairs: Iterable[P],
      extractKey: P => String,
      encodeValue: V => Unit
  ): Unit = {
    out.writeObjectStart()
    val iter = pairs.iterator
    while (iter.hasNext) {
      val p = iter.next()
      out.writeKey(extractKey(p))
      encodeValue(p.asInstanceOf[V]) // The caller should handle the value extraction
    }
    out.writeObjectEnd()
  }

  def writeMapStringKeyed[V](
      out: JsonWriter,
      entries: Iterable[(String, V)],
      encodeValue: V => Unit
  ): Unit = {
    out.writeObjectStart()
    val iter = entries.iterator
    while (iter.hasNext) {
      val (key, value) = iter.next()
      out.writeKey(key)
      encodeValue(value)
    }
    out.writeObjectEnd()
  }

  def writeEnumAsString(out: JsonWriter, typeName: String): Unit =
    out.writeVal(typeName)

  def writeScalaEnumValueId(out: JsonWriter, value: Any, asString: Boolean): Unit =
    if (asString) out.writeValAsString(value.asInstanceOf[scala.Enumeration#Value].id)
    else out.writeVal(value.asInstanceOf[scala.Enumeration#Value].id)

  def readEnumAsString[A](in: JsonReader)(dispatch: String => A): A = {
    val typeName = in.readString(null)
    dispatch(typeName)
  }

  def readScalaEnumValueId[A](in: JsonReader, asString: Boolean)(dispatch: Int => A): A =
    // as jsoniter-scala: `expected '"'` / `expected digit` for other tokens
    if (asString) {
      if (in.isNextToken('"'.toByte)) {
        in.rollbackToken()
        dispatch(in.readStringAsInt())
      } else in.decodeError("expected '\"'")
    } else {
      val t = in.nextToken()
      if ((t >= '0' && t <= '9') || t == '-') {
        in.rollbackToken()
        dispatch(in.readInt())
      } else in.decodeError("expected digit")
    }

  def scalaEnumValueId(value: Any): Int =
    value.asInstanceOf[scala.Enumeration#Value].id

  def readCirceLikeObject[A](in: JsonReader)(
      stringDispatch: String => A,
      wrapperDispatch: String => A
  ): A =
    if (in.isNextToken('"')) {
      in.rollbackToken()
      readEnumAsString[A](in)(stringDispatch)
    } else {
      in.rollbackToken()
      readWrapped[A](in)(wrapperDispatch)
    }

  def writeWrapped(out: JsonWriter, typeName: String)(encodeInner: => Unit): Unit = {
    out.writeObjectStart()
    out.writeKey(typeName)
    encodeInner
    out.writeObjectEnd()
  }

  def writeWithDiscriminator(out: JsonWriter, discriminatorField: String, typeName: String)(
      encodeFields: => Unit
  ): Unit = {
    // We need to inject the discriminator as the first field.
    // The encodeFields writes: writeObjectStart(), writeKey(f1), ..., writeObjectEnd()
    // But we need to intercept to add the discriminator before the other fields.
    // Since we can't intercept, we'll write the discriminator first then relay the other fields.
    out.writeObjectStart()
    out.writeKey(discriminatorField)
    out.writeVal(typeName)
    // Now the encodeFields would normally write start/fields/end for a case class.
    // We need encodeFields to write just the fields without start/end.
    // This requires a different approach - encodeFields should just be the field writes.
    // For now, let's handle this by not calling encodeFields directly.
    // Instead, encodeFields is the full object encoding. We'll need to restructure.
    // Actually, the macro generates writeObjectStart + fields + writeObjectEnd for case classes.
    // For discriminator mode, we need to replace that with just the fields.
    // Let's handle this at the macro level instead.
    encodeFields // This includes writeObjectStart/writeObjectEnd which is wrong for discriminator mode
    out.writeObjectEnd()
  }

  // --- Decoder helpers ---

  /** Top-level decoding: as jsoniter-scala, a JSON `null` decodes as the `default` argument of `decodeValue` when it is
    * not `null` (codecs' `nullValue`s are `None` / empty collections / zeros); otherwise the decoder handles `null`.
    */
  def readNullAsDefaultArgument[A](in: JsonReader, default: A, applies: Boolean)(decode: JsonReader => A): A =
    if (!applies || (default.asInstanceOf[AnyRef] eq null)) decode(in)
    else if (in.isNextToken('n'.toByte)) {
      // A token which starts like `null` but is not `null` is reported by the type's own decoder (its message says
      // what was expected, e.g. jsoniter-scala's `expected value or null` for options).
      in.rollbackToken()
      in.setMark()
      val isNull =
        try {
          val _ = in.nextToken()
          val _ = in.readNullOrError[AnyRef](in, "expected null")
          true
        } catch {
          case _: com.github.plokhotnyuk.jsoniter_scala.core.JsonReaderException => false
        }
      if (isNull) {
        in.resetMark()
        default
      } else {
        in.rollbackToMark()
        decode(in)
      }
    } else {
      in.rollbackToken()
      decode(in)
    }

  /** [[readNullAsDefaultArgument]] without the decoding function: `true` when the next value is a JSON `null` (then
    * consumed), otherwise the reader is left where it was (also before a token which only starts like `null`: it is
    * reported by the type's own decoder). The generated `decodeValue` calls the decoder itself, so no function value is
    * allocated and applied per call.
    */
  def isNullArgument(in: JsonReader): Boolean =
    if (in.isNextToken('n'.toByte)) {
      in.rollbackToken()
      in.setMark()
      val isNull =
        try {
          val _ = in.nextToken()
          val _ = in.readNullOrError[AnyRef](in, "expected null")
          true
        } catch {
          case _: com.github.plokhotnyuk.jsoniter_scala.core.JsonReaderException => false
        }
      if (isNull) in.resetMark()
      else in.rollbackToMark()
      isNull
    } else {
      in.rollbackToken()
      false
    }

  def readOption[A](in: JsonReader)(decodeInner: JsonReader => A): Option[A] =
    if (in.isNextToken('n'.toByte)) {
      in.readNullOrError[Option[A]](None, "expected value or null")
    } else {
      in.rollbackToken()
      Some(decodeInner(in))
    }

  /** `readOption` for `Option[Option[_]]` with `skipNestedOptionValues`: a JSON `null` decodes as `Some(None)` (an
    * absent field still decodes as `None`), as in jsoniter-scala.
    */
  def readNestedOption[A](in: JsonReader, skipNestedOptionValues: Boolean)(decodeInner: JsonReader => A): Option[A] =
    if (in.isNextToken('n'.toByte)) {
      in.readNullOrError[Option[A]](
        if (skipNestedOptionValues) Some(None.asInstanceOf[A]) else None,
        "expected value or null"
      )
    } else {
      in.rollbackToken()
      Some(decodeInner(in))
    }

  /** An `Option` nested directly in another `Option` (without `skipNestedOptionValues`) is encoded as jsoniter-scala
    * encodes it: as the ADT `Option` (leaves `scala.Some` with a `value` field and `scala.None`), using the config's
    * ADT encoding: `{"type":"Some","value":1}` / `{"type":"None"}` with a discriminator, `{"Some":{"value":1}}` /
    * `"None"` without (`{"None":{}}` with `circeLikeObjectEncoding`). So `Some(None)` survives a round-trip.
    */
  def writeNestedOptionAsAdt[A](out: JsonWriter, x: Option[A], config: JsoniterConfig)(encodeValue: A => Unit): Unit = {
    val valueKey = config.fieldNameMapper("value")
    if ((x ne null) && x.isDefined) {
      val someName = config.adtLeafClassNameMapper("scala.Some")
      config.discriminatorFieldName match {
        case Some(discriminator) =>
          out.writeObjectStart()
          out.writeKey(discriminator)
          out.writeVal(someName)
          out.writeKey(valueKey)
          encodeValue(x.get)
          out.writeObjectEnd()
        case None =>
          out.writeObjectStart()
          out.writeKey(someName)
          out.writeObjectStart()
          out.writeKey(valueKey)
          encodeValue(x.get)
          out.writeObjectEnd()
          out.writeObjectEnd()
      }
    } else {
      val noneName = config.adtLeafClassNameMapper("scala.None")
      config.discriminatorFieldName match {
        case Some(discriminator) =>
          out.writeObjectStart()
          out.writeKey(discriminator)
          out.writeVal(noneName)
          out.writeObjectEnd()
        case None =>
          if (config.circeLikeObjectEncoding) {
            out.writeObjectStart()
            out.writeKey(noneName)
            out.writeObjectStart()
            out.writeObjectEnd()
            out.writeObjectEnd()
          } else out.writeVal(noneName)
      }
    }
  }

  /** Reads what [[writeNestedOptionAsAdt]] writes. */
  def readNestedOptionAsAdt[A](in: JsonReader, config: JsoniterConfig)(decodeValue: JsonReader => A): Option[A] = {
    val someName = config.adtLeafClassNameMapper("scala.Some")
    val noneName = config.adtLeafClassNameMapper("scala.None")
    val valueKey = config.fieldNameMapper("value")
    config.discriminatorFieldName match {
      case Some(discriminator) =>
        readWithDiscriminator[Option[A]](in, discriminator, config.requireDiscriminatorFirst) { (typeName, afterOpen) =>
          if (typeName == someName)
            Some(readValueField(in, valueKey, discriminator, afterOpen, config)(decodeValue))
          else if (typeName == noneName) {
            readInlineObjectWithoutFields(in, true, null, false, afterOpen)
            None
          } else unknownDiscriminator[Option[A]](in, discriminator)
        }
      case None =>
        if (in.isNextToken('"'.toByte)) {
          in.rollbackToken()
          val name = in.readString(null)
          if (name == noneName) None else in.discriminatorError()
        } else {
          in.rollbackToken()
          readWrapped[Option[A]](in) { name =>
            if (name == someName) {
              if (!in.isNextToken('{'.toByte)) in.decodeError("expected '{'")
              Some(readValueField(in, valueKey, null, true, config)(decodeValue))
            } else if (name == noneName) {
              readSingletonObject(in)
              None
            } else in.discriminatorError()
          }
        }
    }
  }

  /** Reads the rest of an object with the single `valueKey` field (see `readObjectInline` for `afterOpen`). */
  private def readValueField[A](
      in: JsonReader,
      valueKey: String,
      discriminator: String,
      afterOpen: Boolean,
      config: JsoniterConfig
  )(decodeValue: JsonReader => A): A = {
    var value: A = null.asInstanceOf[A]
    var present = false
    val hasKeys =
      if (afterOpen) {
        if (in.isNextToken('}'.toByte)) false
        else {
          in.rollbackToken()
          true
        }
      } else if (in.isNextToken(','.toByte)) true
      else {
        if (!in.isCurrentToken('}'.toByte)) in.objectEndOrCommaError()
        false
      }
    if (hasKeys) {
      var discriminatorSeen = !afterOpen || (discriminator eq null)
      var l = -1
      while (l < 0 || in.isNextToken(','.toByte)) {
        l = in.readKeyAsCharBuf()
        if (in.isCharBufEqualsTo(l, valueKey)) {
          if (present && config.checkFieldDuplication) in.duplicatedKeyError(l)
          present = true
          value = decodeValue(in)
        } else if ((discriminator ne null) && in.isCharBufEqualsTo(l, discriminator)) {
          if (discriminatorSeen && config.checkFieldDuplication) in.duplicatedKeyError(l)
          discriminatorSeen = true
          in.skip()
        } else if (config.skipUnexpectedFields) in.skip()
        else in.unexpectedKeyError(l)
      }
      if (!in.isCurrentToken('}'.toByte)) in.objectEndOrCommaError()
    }
    if (!present) in.requiredFieldError(valueKey)
    value
  }

  def readCollection[Item, Coll](
      in: JsonReader,
      decodeItem: JsonReader => Item,
      factory: scala.collection.Factory[Item, Coll],
      maxInserts: Int
  ): Coll = {
    val builder = factory.newBuilder
    if (openArray(in, nullAsEmpty = true) && !in.isNextToken(']'.toByte)) {
      in.rollbackToken()
      // as jsoniter-scala: checked after every insert (so a limit of 0 rejects the first element)
      var count = 1
      builder += decodeItem(in)
      if (count > maxInserts) in.decodeError("too many set inserts")
      while (in.isNextToken(','.toByte)) {
        builder += decodeItem(in)
        count += 1
        if (count > maxInserts) in.decodeError("too many set inserts")
      }
      if (!in.isCurrentToken(']'.toByte)) in.decodeError("expected ']' or ','")
    }
    builder.result()
  }

  def readMap[V, M](
      in: JsonReader,
      decodeValue: JsonReader => V,
      factory: scala.collection.Factory[(String, V), M],
      maxInserts: Int
  ): M = {
    val builder = factory.newBuilder
    if (openObject(in, nullAsEmpty = true) && !in.isNextToken('}'.toByte)) {
      in.rollbackToken()
      // as jsoniter-scala: checked after every insert (so a limit of 0 rejects the first entry)
      var count = 1
      val key = in.readKeyAsString()
      builder += ((key, decodeValue(in)))
      if (count > maxInserts) in.decodeError("too many map inserts")
      while (in.isNextToken(','.toByte)) {
        val k = in.readKeyAsString()
        builder += ((k, decodeValue(in)))
        count += 1
        if (count > maxInserts) in.decodeError("too many map inserts")
      }
      if (!in.isCurrentToken('}'.toByte)) in.decodeError("expected '}' or ','")
    }
    builder.result()
  }

  /** Reads a JSON object for a type without (non-transient) fields. Every key is skipped when `skipUnexpected`,
    * otherwise only `allowedKey` (a discriminator emitted by `alwaysEmitDiscriminator`, or `null`) is, and other keys
    * fail with jsoniter-scala's `unexpected field` error. When `alreadyOpened`, the `{` and the discriminator of a
    * sealed trait were consumed already, and only the rest of the object is read.
    */
  def readObjectWithoutFields(
      in: JsonReader,
      skipUnexpected: Boolean,
      allowedKey: String,
      alreadyOpened: Boolean
  ): Unit = {
    val hasKeys =
      if (alreadyOpened) {
        if (in.isNextToken(','.toByte)) true
        else {
          if (!in.isCurrentToken('}'.toByte)) in.objectEndOrCommaError()
          false
        }
      } else {
        if (!in.isNextToken('{'.toByte)) in.decodeError("expected '{'")
        if (in.isNextToken('}'.toByte)) false
        else {
          in.rollbackToken()
          true
        }
      }
    if (hasKeys) {
      var l = -1
      while (l < 0 || in.isNextToken(','.toByte)) {
        l = in.readKeyAsCharBuf()
        if (skipUnexpected || ((allowedKey ne null) && in.isCharBufEqualsTo(l, allowedKey))) in.skip()
        else in.unexpectedKeyError(l)
      }
      if (!in.isCurrentToken('}'.toByte)) in.objectEndOrCommaError()
    }
  }

  /** Reads an object of a type without fields, skipping any keys (jsoniter-scala skips the content of objects decoded
    * as case objects).
    */
  def readEmptyObject(in: JsonReader): Unit =
    readObjectWithoutFields(in, skipUnexpected = true, null, alreadyOpened = false)

  /** Reads the JSON value of a singleton (a case object, a parameterless enum case), as jsoniter-scala: an object is
    * skipped whole whatever it contains, and a JSON `null` is the singleton too (its codec's `nullValue`).
    */
  def readSingletonObject(in: JsonReader): Unit =
    if (in.isNextToken('{'.toByte)) {
      in.rollbackToken()
      in.skip()
    } else {
      val _ = in.readNullOrTokenError[AnyRef](in, '{'.toByte)
    }

  /** `[key, value]` pairs of `mapAsArray`: `[` before the key, `,` between, `]` after the value. */
  def openPair(in: JsonReader): Unit = if (!in.isNextToken('['.toByte)) in.decodeError("expected '['")
  def pairSeparator(in: JsonReader): Unit =
    if (!in.isNextToken(','.toByte)) in.commaError()
  def closePair(in: JsonReader): Unit = if (!in.isNextToken(']'.toByte)) in.arrayEndError()

  /** Reads `{}` or `null` as `Unit` (upstream jsoniter-scala has no `Unit` codec; this one is balanced). */
  def readUnit(in: JsonReader): Unit =
    if (in.isNextToken('n'.toByte)) in.readNullOrError((), "expected '{' or null")
    else {
      in.rollbackToken()
      if (!in.isNextToken('{'.toByte) || !in.isNextToken('}'.toByte)) in.decodeError("expected '{}' or null")
    }

  /** Opens a JSON array; when `nullAsEmpty`, a JSON `null` is consumed instead and `false` is returned (the collection
    * is empty), as jsoniter-scala does for collections (`readNullOrTokenError(default, '[')`).
    */
  def openArray(in: JsonReader, nullAsEmpty: Boolean): Boolean =
    if (in.isNextToken('['.toByte)) true
    else if (nullAsEmpty) in.readNullOrTokenError(false, '['.toByte)
    else in.decodeError("expected '['")

  /** Like [[openArray]], for JSON objects. */
  def openObject(in: JsonReader, nullAsEmpty: Boolean): Boolean =
    if (in.isNextToken('{'.toByte)) true
    else if (nullAsEmpty) in.readNullOrTokenError(false, '{'.toByte)
    else in.decodeError("expected '{'")

  /** jsoniter-scala's `???` of the missing direction (`decodingOnly`/`encodingOnly`): "an implementation is missing".
    */
  def notImplemented[A]: A = throw new NotImplementedError()

  /** The decoding of a codec derived only for a user's codec to encode with. */
  def encodingOnlyDecodeValue[A](in: JsonReader, default: A): A = {
    val _ = (in, default)
    throw new NotImplementedError("this codec was derived only to encode values with a user's codec")
  }

  /** The encoding of a codec derived only for a user's codec to decode with. */
  def decodingOnlyEncodeValue[A](x: A, out: JsonWriter): Unit = {
    val _ = (x, out)
    throw new NotImplementedError("this codec was derived only to decode values with a user's codec")
  }

  /** Decodes a field of type `::` that has a default value: an empty JSON array decodes as the default (as in
    * jsoniter-scala, `::` having no empty value), anything else with `decode`.
    */
  def readEmptyArrayAsDefault[A](in: JsonReader, default: A)(decode: JsonReader => A): A = {
    in.setMark()
    if (in.isNextToken('['.toByte)) {
      if (in.isNextToken(']'.toByte)) {
        in.resetMark()
        default
      } else {
        in.rollbackToMark()
        decode(in)
      }
    } else {
      in.resetMark()
      in.readNullOrTokenError(default, '['.toByte)
    }
  }

  /** Decodes a field that has a default value: a JSON `null` decodes as the default (as in jsoniter-scala, which passes
    * the field's current value as `default` to the field's decoder).
    */
  /** [[readNullAsDefault]] without the thunk and the decoder function: reads a JSON `null` and returns `true`, or
    * leaves the reader before the value and returns `false` (`if (readNullForDefault(in)) default else decode(in)`).
    */
  def readNullForDefault(in: JsonReader): Boolean =
    if (in.isNextToken('n'.toByte)) {
      in.readNullOrError((), "expected value or null")
      true
    } else {
      in.rollbackToken()
      false
    }

  @inline def readNullAsDefault[A](in: JsonReader, default: => A)(decode: JsonReader => A): A =
    if (in.isNextToken('n'.toByte)) in.readNullOrError(default, "expected value or null")
    else {
      in.rollbackToken()
      decode(in)
    }

  /** A decoded collection/map field that came out empty (from `[]`/`{}`) is the field's default, as in jsoniter-scala
    * (whose collection decoders return their `default` argument for an empty JSON array/object).
    */
  /** Whether `value` is an empty collection, array or map ([[emptyAsDefault]] without the default thunk). */
  def isEmptyValue(value: Any): Boolean = value match {
    case it: Iterable[?]             => it.isEmpty
    case arr: Array[?]               => arr.length == 0
    case it: java.util.Collection[?] => it.isEmpty
    case m: java.util.Map[?, ?]      => m.isEmpty
    case _                           => false
  }

  def emptyAsDefault[A](value: A, default: => A): A = (value: Any) match {
    case it: Iterable[?]             => if (it.isEmpty) default else value
    case arr: Array[?]               => if (arr.length == 0) default else value
    case it: java.util.Collection[?] => if (it.isEmpty) default else value
    case m: java.util.Map[?, ?]      => if (m.isEmpty) default else value
    case _                           => value
  }

  /** MathContext used to round decoded `BigDecimal`s to `bigDecimalPrecision` (same as jsoniter-scala). */
  def mathContext(precision: Int): java.math.MathContext =
    if (precision == java.math.MathContext.DECIMAL128.getPrecision) java.math.MathContext.DECIMAL128
    else new java.math.MathContext(precision, java.math.RoundingMode.HALF_EVEN)

  /** `==` for values, contents comparison for arrays (`transientDefault` of array-typed fields). */
  def valueEquals(a: Any, b: Any): Boolean = (a, b) match {
    case (x: Array[?], y: Array[?]) => java.util.Objects.deepEquals(x, y)
    case _                          => a == b
  }

  /** Reads the rest of an ADT leaf object without (non-transient) fields in discriminator mode. When `afterOpen`, the
    * reader is right after the `{` (the object was re-read from a mark, `requireDiscriminatorFirst = false`) and the
    * discriminator is still in the object; otherwise the discriminator was consumed already. The discriminator is
    * skipped (a second one is a duplicate when `checkDuplication`), other keys are skipped when `skipUnexpected` or
    * fail with jsoniter-scala's `unexpected field` error.
    */
  def readInlineObjectWithoutFields(
      in: JsonReader,
      skipUnexpected: Boolean,
      discriminator: String,
      checkDuplication: Boolean,
      afterOpen: Boolean
  ): Unit = {
    val hasKeys =
      if (afterOpen) {
        if (in.isNextToken('}'.toByte)) false
        else {
          in.rollbackToken()
          true
        }
      } else if (in.isNextToken(','.toByte)) true
      else {
        if (!in.isCurrentToken('}'.toByte)) in.objectEndOrCommaError()
        false
      }
    if (hasKeys) {
      var discriminatorSeen = !afterOpen
      var l = -1
      while (l < 0 || in.isNextToken(','.toByte)) {
        l = in.readKeyAsCharBuf()
        if ((discriminator ne null) && in.isCharBufEqualsTo(l, discriminator)) {
          if (discriminatorSeen && checkDuplication) in.duplicatedKeyError(l)
          discriminatorSeen = true
          in.skip()
        } else if (skipUnexpected) in.skip()
        else in.unexpectedKeyError(l)
      }
      if (!in.isCurrentToken('}'.toByte)) in.objectEndOrCommaError()
    }
  }

  def readObject[A](
      in: JsonReader,
      fieldCount: Int,
      construct: Array[Any] => A
  )(dispatch: (String, Array[Any], JsonReader) => Unit): A = {
    val arr = newFieldArray(fieldCount)
    if (!in.isNextToken('{'.toByte)) in.decodeError("expected '{'")
    if (!in.isNextToken('}'.toByte)) {
      in.rollbackToken()
      val key = in.readKeyAsString()
      dispatch(key, arr, in)
      while (in.isNextToken(','.toByte)) {
        val k = in.readKeyAsString()
        dispatch(k, arr, in)
      }
      if (!in.isCurrentToken('}'.toByte)) in.decodeError("expected '}' or ','")
    }
    construct(arr)
  }

  def readObjectOptimized[A](
      in: JsonReader,
      fieldCount: Int,
      construct: Array[Any] => A
  )(dispatch: (String, Array[Any], JsonReader) => Unit): A = {
    val arr = newFieldArray(fieldCount)
    if (!in.isNextToken('{'.toByte)) in.decodeError("expected '{'")
    if (!in.isNextToken('}'.toByte)) {
      in.rollbackToken()
      dispatch(in.readKeyAsString(), arr, in)
      while (in.isNextToken(','.toByte))
        dispatch(in.readKeyAsString(), arr, in)
      if (!in.isCurrentToken('}'.toByte)) in.objectEndOrCommaError()
    }
    construct(arr)
  }

  def readObjectDirect[A](in: JsonReader, construct: => A)(dispatch: (String, JsonReader) => Unit): A = {
    if (!in.isNextToken('{'.toByte)) in.decodeError("expected '{'")
    if (!in.isNextToken('}'.toByte)) {
      in.rollbackToken()
      dispatch(in.readKeyAsString(), in)
      while (in.isNextToken(','.toByte))
        dispatch(in.readKeyAsString(), in)
      if (!in.isCurrentToken('}'.toByte)) in.objectEndOrCommaError()
    }
    construct
  }

  /** Reads the remaining fields of an ADT leaf object in discriminator mode. When `afterOpen`, the reader is right
    * after the `{` (the object was re-read from a mark, `requireDiscriminatorFirst = false`): the first occurrence of
    * the `discriminator` key is skipped here, later ones reach `dispatch` (which treats them as duplicates). Otherwise
    * the discriminator was consumed already and the reader is right after its value.
    */
  def readObjectInline[A](
      in: JsonReader,
      fieldCount: Int,
      construct: Array[Any] => A,
      afterOpen: Boolean,
      discriminator: String
  )(dispatch: (String, Array[Any], JsonReader) => Unit): A = {
    val arr = newFieldArray(fieldCount)
    val hasKeys =
      if (afterOpen) {
        if (in.isNextToken('}'.toByte)) false
        else {
          in.rollbackToken()
          true
        }
      } else if (in.isNextToken(','.toByte)) true
      else {
        if (!in.isCurrentToken('}'.toByte)) in.objectEndOrCommaError()
        false
      }
    if (hasKeys) {
      var discriminatorSeen = !afterOpen
      var first = true
      while (first || in.isNextToken(','.toByte)) {
        first = false
        val key = in.readKeyAsString()
        if (!discriminatorSeen && key == discriminator) {
          discriminatorSeen = true
          in.skip()
        } else dispatch(key, arr, in)
      }
      if (!in.isCurrentToken('}'.toByte)) in.objectEndOrCommaError()
    }
    construct(arr)
  }

  def readWrapped[A](in: JsonReader)(dispatch: String => A): A = readWrapped[A](in, "expected '{'")(dispatch)

  /** `readWrapped` failing with `notObjectError` (jsoniter-scala's `expected '"' or '{'` / `expected '"'`) when the
    * value is not a JSON object.
    */
  def readWrapped[A](in: JsonReader, notObjectError: String)(dispatch: String => A): A = {
    if (!in.isNextToken('{'.toByte)) in.decodeError(notObjectError)
    val typeName = in.readKeyAsString()
    val result = dispatch(typeName)
    if (!in.isNextToken('}'.toByte)) in.objectEndOrCommaError()
    result
  }

  /** Reads an ADT object in discriminator mode and dispatches on the discriminator value; `dispatch` receives the value
    * and whether the reader is right after the object's `{` (`afterOpen`, see `readObjectInline`) or right after the
    * discriminator value. As in jsoniter-scala: with `requireFirst` the discriminator must be the first key (`expected
    * key: "type"` otherwise); without it, the decoder marks the object start, skips to the discriminator (`missing
    * required field "type"` when absent) and re-reads the object from the mark.
    */
  def readWithDiscriminator[A](in: JsonReader, discriminatorField: String, requireFirst: Boolean)(
      dispatch: (String, Boolean) => A
  ): A = readWithDiscriminator[A](in, discriminatorField, requireFirst, false)(dispatch)

  /** With `markObjectStart`, a mark is set right before the object's `{` while `dispatch` runs, so that a leaf decoded
    * by a user-provided codec can `rollbackToMark()` and read the whole object (as jsoniter-scala does).
    */
  def readWithDiscriminator[A](
      in: JsonReader,
      discriminatorField: String,
      requireFirst: Boolean,
      markObjectStart: Boolean
  )(
      dispatch: (String, Boolean) => A
  ): A = readWithDiscriminator[A](in, discriminatorField, requireFirst, markObjectStart, null)(dispatch)

  /** With `isLeafName` (if not `null`), an unknown discriminator value found when the discriminator is not the first
    * key is reported where it was read (as jsoniter-scala does), not after re-reading the object from its start.
    */
  def readWithDiscriminator[A](
      in: JsonReader,
      discriminatorField: String,
      requireFirst: Boolean,
      markObjectStart: Boolean,
      isLeafName: String => Boolean
  )(
      dispatch: (String, Boolean) => A
  ): A =
    if (requireFirst) {
      if (markObjectStart) in.setMark()
      if (!in.isNextToken('{'.toByte)) in.decodeError("expected '{'")
      if (!in.isCharBufEqualsTo(in.readKeyAsCharBuf(), discriminatorField))
        in.decodeError("expected key: \"" + discriminatorField + "\"")
      val result = dispatch(in.readString(null), false)
      if (markObjectStart) releaseMark(in)
      result
    } else {
      in.setMark()
      if (in.isNextToken('{'.toByte)) {
        if (in.skipToKey(discriminatorField)) {
          val typeName = in.readString(null)
          if ((isLeafName ne null) && !isLeafName(typeName)) {
            in.resetMark()
            in.discriminatorValueError(discriminatorField)
          }
          in.rollbackToMark()
          if (markObjectStart) in.setMark()
          val _ = in.isNextToken('{'.toByte)
          val result = dispatch(typeName, true)
          if (markObjectStart) releaseMark(in)
          result
        } else in.requiredFieldError(discriminatorField)
      } else {
        in.resetMark()
        in.decodeError("expected '{'")
      }
    }

  // Nested decoders may have used (and released) the reader's single mark meanwhile.
  private def releaseMark(in: JsonReader): Unit =
    try in.resetMark()
    catch { case _: IllegalStateException => () }

  /** A leaf with a user-provided codec in discriminator mode: re-reads the whole object with it. */
  def readWholeObjectWith[A](in: JsonReader, codec: JsonValueCodec[A]): A = {
    in.rollbackToMark()
    in.setMark() // released by readWithDiscriminator
    codec.decodeValue(in, codec.nullValue)
  }

  /** jsoniter-scala's error for an unknown discriminator value (`illegal value of discriminator field "type"`), or for
    * an unknown leaf name without a discriminator field (`illegal discriminator`).
    */
  def unknownDiscriminator[A](in: JsonReader, discriminatorField: String): A =
    if (discriminatorField eq null) in.discriminatorError()
    else in.discriminatorValueError(discriminatorField)

  /** Write a map with custom key encoding. */
  def writeMapWithKeyEncoder[K, V](
      out: JsonWriter,
      entries: Iterable[(K, V)],
      encodeKey: (K, JsonWriter) => Unit,
      encodeValue: V => Unit
  ): Unit = {
    out.writeObjectStart()
    val iter = entries.iterator
    while (iter.hasNext) {
      val (key, value) = iter.next()
      encodeKey(key, out)
      encodeValue(value)
    }
    out.writeObjectEnd()
  }

  /** Read a map with custom key decoding. */
  def readMapWithKeyDecoder[K, V, M](
      in: JsonReader,
      decodeKey: JsonReader => K,
      decodeValue: JsonReader => V,
      factory: scala.collection.Factory[(K, V), M],
      maxInserts: Int
  ): M = {
    val builder = factory.newBuilder
    if (openObject(in, nullAsEmpty = true) && !in.isNextToken('}'.toByte)) {
      in.rollbackToken()
      // as jsoniter-scala: checked after every insert (so a limit of 0 rejects the first entry)
      var count = 1
      val key = decodeKey(in)
      builder += ((key, decodeValue(in)))
      if (count > maxInserts) in.decodeError("too many map inserts")
      while (in.isNextToken(','.toByte)) {
        val k = decodeKey(in)
        builder += ((k, decodeValue(in)))
        count += 1
        if (count > maxInserts) in.decodeError("too many map inserts")
      }
      if (!in.isCurrentToken('}'.toByte)) in.decodeError("expected '}' or ','")
    }
    builder.result()
  }

  // --- mapAsArray helpers ---

  def writeMapAsArray[K, V](
      out: JsonWriter,
      entries: Iterable[(K, V)],
      encodeKey: K => Unit,
      encodeValue: V => Unit
  ): Unit = {
    out.writeArrayStart()
    val iter = entries.iterator
    while (iter.hasNext) {
      val (key, value) = iter.next()
      out.writeArrayStart()
      encodeKey(key)
      encodeValue(value)
      out.writeArrayEnd()
    }
    out.writeArrayEnd()
  }

  def readMapAsArray[K, V, M](
      in: JsonReader,
      decodeKey: JsonReader => K,
      decodeValue: JsonReader => V,
      factory: scala.collection.Factory[(K, V), M],
      maxInserts: Int
  ): M = {
    val builder = factory.newBuilder
    if (openArray(in, nullAsEmpty = true) && !in.isNextToken(']'.toByte)) {
      in.rollbackToken()
      // as jsoniter-scala: checked after every insert (so a limit of 0 rejects the first entry)
      var count = 1
      if (!in.isNextToken('['.toByte)) in.decodeError("expected '['")
      val k = decodeKey(in)
      if (!in.isNextToken(','.toByte)) in.commaError()
      val v = decodeValue(in)
      if (count > maxInserts) in.decodeError("too many map inserts")
      if (!in.isNextToken(']'.toByte)) in.arrayEndError()
      builder += ((k, v))
      while (in.isNextToken(','.toByte)) {
        if (!in.isNextToken('['.toByte)) in.decodeError("expected '['")
        val k = decodeKey(in)
        if (!in.isNextToken(','.toByte)) in.commaError()
        val v = decodeValue(in)
        count += 1
        if (count > maxInserts) in.decodeError("too many map inserts")
        if (!in.isNextToken(']'.toByte)) in.arrayEndError()
        builder += ((k, v))
      }
      if (!in.isCurrentToken(']'.toByte)) in.decodeError("expected ']' or ','")
    }
    builder.result()
  }

  /** Cast an `Any` value to `A`, using a decode function purely for type inference. */
  @scala.annotation.nowarn("msg=unused explicit parameter")
  def unsafeCast[A](value: Any, decodeFn: JsonReader => A): A = value.asInstanceOf[A]

  // --- Validation helpers ---

  /** Marks slots of [[readObject]]/`readObjectInline` arrays whose fields were absent from the JSON object (`null`
    * cannot be used, because it is a legal decoded value).
    */
  private object AbsentField

  @inline def isAbsentField(value: Any): Boolean = value.asInstanceOf[AnyRef] eq AbsentField

  /** For a `scala.transient` field with a runtime config: skips the value (keeping the slot absent, so it gets the
    * default) when `scalaTransientSupport` is on.
    */
  def readUnlessTransient(in: JsonReader, transient: Boolean, decode: JsonReader => Any): Any =
    if (transient) {
      in.skip()
      AbsentField
    } else decode(in)

  /** The keys of a case class decoder whose field names are only known at runtime (a config the macro could not
    * evaluate), built once per codec instance: a key is looked up by hash instead of being compared with every field's
    * name (each computed with `fieldNameMapper`) on every key of every decode.
    *
    * @param names
    *   the (mapped) key of each field, in the order of the decoder's field array
    */
  final class FieldIndex(names: Array[String]) {
    private val indices: java.util.HashMap[String, Integer] = {
      val map = new java.util.HashMap[String, Integer](names.length * 2)
      var i = names.length - 1
      while (i >= 0) { // the first field wins when names collide, as with a chain of comparisons
        map.put(names(i), Integer.valueOf(i))
        i -= 1
      }
      map
    }

    /** The index of the field with this key, `-1` for an unknown key. */
    def indexOf(key: String): Int = {
      val i = indices.get(key)
      if (i eq null) -1 else i.intValue
    }

    /** The key of the field at index `i`. */
    def name(i: Int): String = names(i)
  }

  def fieldIndex(names: Array[String]): FieldIndex = new FieldIndex(names)

  /** The keys of a case class decoder that reads keys with `JsonReader.readKeyAsCharBuf`, built once per codec
    * instance: as jsoniter-scala's `JsonCodecMaker` does for more than a few keys, a key is found by its hash
    * (`JsonReader.charBufToHashCode`) and one comparison instead of a comparison with every key.
    *
    * @param names
    *   the keys, without duplicates
    */
  final class KeyTable(names: Array[String]) {
    // the keys' hashes, sorted, and the index of the key of each hash
    private val indices: Array[Int] = names.indices.sortBy(i => hashOf(names(i))).toArray
    private val hashes: Array[Int] = indices.map(i => hashOf(names(i)))

    private def hashOf(name: String): Int = JsonReader.toHashCode(name.toCharArray, name.length)

    /** The index of the key in the reader's char buffer (of length `len`), `-1` for an unknown key. */
    def indexOf(in: JsonReader, len: Int): Int = {
      val hash = in.charBufToHashCode(len)
      var low = 0
      var high = hashes.length
      while (low < high) { // the first position whose hash is not lower
        val middle = (low + high) >>> 1
        if (hashes(middle) < hash) low = middle + 1 else high = middle
      }
      var found = -1
      while (found < 0 && low < hashes.length && hashes(low) == hash) {
        if (in.isCharBufEqualsTo(len, names(indices(low)))) found = indices(low)
        low += 1
      }
      found
    }
  }

  def keyTable(names: Array[String]): KeyTable = new KeyTable(names)

  /** A field array of [[readObject]]'s shape (every slot absent), for decoders reading the object themselves. */
  def absentFields(fieldCount: Int): Array[Any] = newFieldArray(fieldCount)

  private def newFieldArray(fieldCount: Int): Array[Any] = {
    val arr = new Array[Any](fieldCount)
    java.util.Arrays.fill(arr.asInstanceOf[Array[AnyRef]], AbsentField)
    arr
  }

  /** Fails with jsoniter-scala's `missing required field "<name>"` error. */
  def missingRequiredField[A](in: JsonReader, fieldName: String): A = in.requiredFieldError(fieldName)

  /** jsoniter-scala's `unexpected field "<name>"` error, for decoders that read keys as `String`s. */
  def unexpectedField(in: JsonReader, fieldName: String): Nothing =
    in.decodeError("unexpected field \"" + fieldName + "\"")

  def throwDuplicateField(in: JsonReader, fieldName: String): Nothing =
    in.decodeError("duplicated field \"" + fieldName + "\"")

  // --- BitSet helpers ---

  def readImmutableBitSet(in: JsonReader, limit: Int): scala.collection.immutable.BitSet =
    readImmutableBitSet(in, limit, false)

  /** As jsoniter-scala: values are JSON numbers (strings with `isStringified`/`@stringified`), `illegal value for bit
    * set` outside of `[0, bitSetValueLimit)`.
    */
  def readImmutableBitSet(in: JsonReader, limit: Int, stringified: Boolean): scala.collection.immutable.BitSet =
    scala.collection.immutable.BitSet.fromBitMaskNoCopy(readBitSetMask(in, limit, stringified))

  def readMutableBitSet(in: JsonReader, limit: Int): scala.collection.mutable.BitSet =
    readMutableBitSet(in, limit, false)

  def readMutableBitSet(in: JsonReader, limit: Int, stringified: Boolean): scala.collection.mutable.BitSet =
    scala.collection.mutable.BitSet.fromBitMaskNoCopy(readBitSetMask(in, limit, stringified))

  /** [[readImmutableBitSet]] with the number options of the config (`allowStringifiedNumbers`,
    * `allowDecimalNotationForIntegers`), as jsoniter-scala reads bit set values as any other `Int`.
    */
  def readImmutableBitSet(
      in: JsonReader,
      stringified: Boolean,
      config: JsoniterConfig
  ): scala.collection.immutable.BitSet =
    scala.collection.immutable.BitSet.fromBitMaskNoCopy(
      readBitSetMask(in, config.bitSetValueLimit, readIntValue(_, stringified, config))
    )

  /** [[readMutableBitSet]] with the number options of the config, see the config-aware [[readImmutableBitSet]]. */
  def readMutableBitSet(in: JsonReader, stringified: Boolean, config: JsoniterConfig): scala.collection.mutable.BitSet =
    scala.collection.mutable.BitSet.fromBitMaskNoCopy(
      readBitSetMask(in, config.bitSetValueLimit, readIntValue(_, stringified, config))
    )

  private def readBitSetMask(in: JsonReader, limit: Int, stringified: Boolean): Array[Long] =
    readBitSetMask(in, limit, (r: JsonReader) => if (stringified) r.readStringAsInt() else r.readInt())

  private def readBitSetMask(in: JsonReader, limit: Int, readValue: JsonReader => Int): Array[Long] = {
    var mask = new Array[Long](2)
    // as jsoniter-scala: a JSON `null` is an empty bit set (the codec's `nullValue`)
    if (!in.isNextToken('['.toByte)) mask = in.readNullOrTokenError(mask, '['.toByte)
    else if (!in.isNextToken(']'.toByte)) {
      in.rollbackToken()
      var first = true
      while (first || in.isNextToken(','.toByte)) {
        first = false
        val v = readValue(in)
        if (v < 0 || v >= limit) in.decodeError("illegal value for bit set")
        val i = v >>> 6
        if (i >= mask.length) mask = java.util.Arrays.copyOf(mask, Math.max(mask.length << 1, i + 1))
        mask(i) |= 1L << v
      }
      if (!in.isCurrentToken(']'.toByte)) in.arrayEndOrCommaError()
    }
    mask
  }

  def writeBitSet(out: JsonWriter, value: scala.collection.BitSet): Unit = writeBitSet(out, value, false)

  def writeBitSet(out: JsonWriter, value: scala.collection.BitSet, stringified: Boolean): Unit = {
    out.writeArrayStart()
    val iter = value.iterator
    if (stringified) while (iter.hasNext) out.writeValAsString(iter.next())
    else while (iter.hasNext) out.writeVal(iter.next())
    out.writeArrayEnd()
  }

  def mapEnumName(
      config: hearth.kindlings.jsoniterderivation.JsoniterConfig,
      caseName: String,
      isJavaEnum: Boolean
  ): String = {
    val base = config.adtLeafClassNameMapper(caseName)
    if (isJavaEnum) config.javaEnumValueNameMapper(base) else base
  }

  // jsoniter-scala's number options (`allowStringifiedNumbers`, `allowDecimalNotationForIntegers`), read as its
  // `JsonCodecMaker` generates them: a JSON string or number depending on the next token, and integers parsed as any
  // number (`JsonReader.readNumber`, a `java.lang.Long`, `BigInteger` or `BigDecimal`) that must be whole and in range.

  /** Whether the next value is a JSON string (the token is rolled back). */
  def isNextStringToken(in: JsonReader): Boolean = {
    val isString = in.isNextToken('"'.toByte)
    in.rollbackToken()
    isString
  }

  private def readAnyNumber(
      in: JsonReader,
      stringified: Boolean,
      allowStringified: Boolean,
      scaleLimit: Int,
      digitsLimit: Int
  ): java.lang.Number =
    if (if (allowStringified) isNextStringToken(in) else stringified)
      in.readStringAsNumber(null, java.math.MathContext.UNLIMITED, scaleLimit, digitsLimit)
    else in.readNumber(null, java.math.MathContext.UNLIMITED, scaleLimit, digitsLimit)

  private def readWholeNumber(in: JsonReader, stringified: Boolean, config: JsoniterConfig, typeName: String): Long = {
    def tooLarge: Nothing = in.decodeError(s"value is too large for $typeName")
    readAnyNumber(
      in,
      stringified,
      config.allowStringifiedNumbers,
      config.bigDecimalScaleLimit,
      config.bigDecimalDigitsLimit
    ) match {
      case l: java.lang.Long        => l.longValue
      case bd: java.math.BigDecimal =>
        if (bd.signum == 0) 0L
        else {
          if (bd.precision - bd.scale > 19) tooLarge
          try bd.longValueExact
          catch {
            case _: ArithmeticException =>
              // trailing zeros are stripped on the error path only, to tell a fraction from an overflow
              if (bd.stripTrailingZeros.scale > 0) in.decodeError("illegal number") else tooLarge
          }
        }
      case bi: java.math.BigInteger =>
        if (bi.bitLength > 63) tooLarge
        bi.longValue
      case _ => tooLarge
    }
  }

  private def readIntegral(
      in: JsonReader,
      stringified: Boolean,
      config: JsoniterConfig,
      typeName: String,
      min: Long,
      max: Long
  ): Long =
    if (config.allowDecimalNotationForIntegers) {
      val v = readWholeNumber(in, stringified, config, typeName)
      if (v < min || v > max) in.decodeError(s"value is too large for $typeName")
      v
    } else if (if (config.allowStringifiedNumbers) isNextStringToken(in) else stringified) {
      typeName match {
        case "byte"  => in.readStringAsByte().toLong
        case "short" => in.readStringAsShort().toLong
        case "int"   => in.readStringAsInt().toLong
        case _       => in.readStringAsLong()
      }
    } else
      typeName match {
        case "byte"  => in.readByte().toLong
        case "short" => in.readShort().toLong
        case "int"   => in.readInt().toLong
        case _       => in.readLong()
      }

  def readByteValue(in: JsonReader, stringified: Boolean, config: JsoniterConfig): Byte =
    readIntegral(in, stringified, config, "byte", Byte.MinValue.toLong, Byte.MaxValue.toLong).toByte

  def readShortValue(in: JsonReader, stringified: Boolean, config: JsoniterConfig): Short =
    readIntegral(in, stringified, config, "short", Short.MinValue.toLong, Short.MaxValue.toLong).toShort

  def readIntValue(in: JsonReader, stringified: Boolean, config: JsoniterConfig): Int =
    readIntegral(in, stringified, config, "int", Int.MinValue.toLong, Int.MaxValue.toLong).toInt

  def readLongValue(in: JsonReader, stringified: Boolean, config: JsoniterConfig): Long =
    readIntegral(in, stringified, config, "long", Long.MinValue, Long.MaxValue)

  def readBigIntValue(in: JsonReader, stringified: Boolean, config: JsoniterConfig): BigInt =
    if (config.allowDecimalNotationForIntegers) {
      if (in.isNextToken('n'.toByte)) in.readNullOrError(null.asInstanceOf[BigInt], "illegal number")
      else {
        in.rollbackToken()
        readAnyNumber(
          in,
          stringified,
          config.allowStringifiedNumbers,
          config.bigDecimalScaleLimit,
          config.bigIntDigitsLimit
        ) match {
          case l: java.lang.Long        => BigInt(l.longValue)
          case bi: java.math.BigInteger => new BigInt(bi)
          case bd: java.math.BigDecimal =>
            if (bd.signum == 0) BigInt(0)
            else {
              if (bd.stripTrailingZeros.scale > 0) in.decodeError("illegal number")
              if (bd.precision - bd.scale >= config.bigIntDigitsLimit)
                in.decodeError("value exceeds limit for number of digits")
              new BigInt(bd.toBigIntegerExact)
            }
          case _ => in.decodeError("illegal number")
        }
      }
    } else if (if (config.allowStringifiedNumbers) isNextStringToken(in) else stringified)
      in.readStringAsBigInt(null, config.bigIntDigitsLimit)
    else in.readBigInt(null, config.bigIntDigitsLimit)

  /** Rejects anything but the opening `token` of a collection, array or map, also a JSON `null`
    * (`allowNullForCollections` off), with jsoniter-scala's error for it: `expected '['` (`'{'` for maps).
    */
  def rejectNullCollection(in: JsonReader, token: Byte): Unit =
    if (in.isNextToken(token)) in.rollbackToken()
    else in.decodeError(s"expected '${token.toChar}'")

  /** `value`, or the marker of a field slot that gets its default value after the object is read (see
    * [[isAbsentField]]) when `isEmpty`.
    */
  def absentWhen[A](value: A, isEmpty: A => Boolean): Any = if (isEmpty(value)) AbsentField else value

  /** For a `::` field with a default value depending on other fields: `null` (the field gets its default after the
    * object is read) for an empty JSON array or (when `acceptNull`) a JSON `null`, otherwise `decode`.
    */
  def readNullOrEmptyArrayAsNull[A](in: JsonReader, acceptNull: Boolean)(decode: JsonReader => A): A = {
    in.setMark()
    if (in.isNextToken('['.toByte) && in.isNextToken(']'.toByte)) {
      in.resetMark()
      null.asInstanceOf[A]
    } else {
      in.rollbackToMark()
      if (acceptNull && in.isNextToken('n'.toByte)) {
        in.readNullOrError((), "expected value or null")
        null.asInstanceOf[A]
      } else {
        if (acceptNull) in.rollbackToken()
        decode(in)
      }
    }
  }
}
