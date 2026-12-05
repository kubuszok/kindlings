package hearth.kindlings.pureconfigderivation.internal.runtime

import com.typesafe.config.{ConfigValue, ConfigValueFactory}
import pureconfig.ConfigCursor
import pureconfig.ConfigReader.Result
import pureconfig.error.{CannotConvert, ConfigReaderFailures, ConvertFailure, KeyNotFound, WrongType}
import pureconfig.{ConfigReader, ConfigWriter}

import scala.jdk.CollectionConverters.*

object PureConfigDerivationUtils {

  class CollectionBuildException(val error: ConfigReaderFailures)
      extends RuntimeException("pureconfig collection decoding error")

  /** Collects the failures of every item of a collection / map, so that (like upstream pureconfig's
    * `ConfigCursor.fluent.mapList` / `mapObject`) all of them are reported, not only the first one.
    */
  final class FailureAccumulator {
    private var failures: ConfigReaderFailures = null
    def add(f: ConfigReaderFailures): Unit = failures = if (failures == null) f else failures ++ f
    def isEmpty: Boolean = failures == null
    def throwIfAny(): Unit = if (failures != null) throw new CollectionBuildException(failures)
  }

  /** Combines the failures of every field of a case class (in the order of the fields) with the unknown-key failures
    * (`bottom`), as upstream pureconfig's `ConfigReader.Result.zipWith` + `ProductHint.bottom` do. Called only when the
    * fail-fast construction failed or `bottom` is defined.
    */
  def combineFieldFailures(
      fieldResults: List[Result[Any]],
      bottom: Option[ConfigReaderFailures]
  ): ConfigReaderFailures = {
    val fieldFailures = fieldResults.collect { case Left(f) => f }
    (fieldFailures ++ bottom.toList).reduce(_ ++ _)
  }

  /** `failures` (`null` when no field has failed yet) followed by the failures of a field's `result`: the merge of
    * [[combineFieldFailures]], one field at a time (generated code merges each field's result as it is read).
    */
  def mergeFieldFailures(failures: ConfigReaderFailures, result: Result[Any]): ConfigReaderFailures =
    result match {
      case Left(f) => if (failures == null) f else failures ++ f
      case _       => failures
    }

  /** `failures` (or `null`) followed by the [[unknownKeysFailures]] of `cursor`, if any. */
  def mergeUnknownKeysFailures(
      failures: ConfigReaderFailures,
      cursor: ConfigCursor,
      usedKeys: Set[String]
  ): ConfigReaderFailures =
    unknownKeysFailures(cursor, usedKeys) match {
      case Some(f) => if (failures == null) f else failures ++ f
      case None    => failures
    }

  /** The `UnknownKey` failures upstream pureconfig's `ProductHint.bottom` reports for the keys of `cursor` that are not
    * `usedKeys`, or `None`.
    */
  def unknownKeysFailures(cursor: ConfigCursor, usedKeys: Set[String]): Option[ConfigReaderFailures] =
    cursor.asObjectCursor.toOption.flatMap { obj =>
      obj.map.toList.collect {
        case (k, keyCur) if !usedKeys.contains(k) => keyCur.failureFor(pureconfig.error.UnknownKey(k))
      } match {
        case Nil          => None
        case head :: tail => Some(ConfigReaderFailures(head, tail*))
      }
    }

  /** Read a field the way upstream pureconfig does: a missing key is passed to readers that read missing keys
    * (`ReadsMissingKeys`, e.g. `Option`), and reported as `KeyNotFound` (with upstream's candidate keys) otherwise.
    */
  def readField[A](obj: pureconfig.ConfigObjectCursor, key: String, reader: ConfigReader[A]): Result[A] = {
    val keyCur = obj.atKeyOrUndefined(key)
    if (!keyCur.isUndefined || reader.isInstanceOf[pureconfig.ReadsMissingKeys]) reader.from(keyCur)
    else obj.failed(KeyNotFound.forKeys(key, obj.keys))
  }

  /** [[readField]] for a key whose cursor (`obj.atKeyOrUndefined(key)`) the caller already has. */
  def readFieldAt[A](
      obj: pureconfig.ConfigObjectCursor,
      key: String,
      keyCur: ConfigCursor,
      reader: ConfigReader[A]
  ): Result[A] =
    if (!keyCur.isUndefined || reader.isInstanceOf[pureconfig.ReadsMissingKeys]) reader.from(keyCur)
    else obj.failed(KeyNotFound.forKeys(key, obj.keys))

  /** [[readerFromFn]] for a derived reader of an `Option`: like upstream's `Option` reader, it reads missing keys. */
  def readerFromFnReadingMissingKeys[A](read: ConfigCursor => Result[A]): ConfigReader[A] =
    new ConfigReader[A] with pureconfig.ReadsMissingKeys {
      override def from(cur: ConfigCursor): Result[A] = read(cur)
    }

  /** Reads a type without fields (a case object, a case class without parameters) the way upstream's derived reader
    * does: the value must be an object and, when unknown keys are not allowed (`ProductHint(allowUnknownKeys =
    * false)`), every key of it is reported as an `UnknownKey`.
    */
  def readEmptyProduct[A](cursor: ConfigCursor, value: A, allowUnknownKeys: Boolean): Result[A] =
    cursor.asObjectCursor match {
      case Right(_) => checkNoKeys(cursor, value, allowUnknownKeys)
      case Left(f)  => Left(f)
    }

  /** `value`, unless unknown keys are not allowed and `cursor` is an object with keys (each an `UnknownKey`). */
  def checkNoKeys[A](cursor: ConfigCursor, value: A, allowUnknownKeys: Boolean): Result[A] =
    if (allowUnknownKeys) Right(value)
    else
      unknownKeysFailures(cursor, Set.empty) match {
        case Some(f) => Left(f)
        case None    => Right(value)
      }

  /** The list a tuple of `size` elements is read from (upstream reads tuples from lists, which HOCON also builds from
    * objects with numeric keys): `WrongType` when the value is not a list, `WrongSizeList` when its size differs.
    */
  def tupleListCursor(cursor: ConfigCursor, size: Int): Result[pureconfig.ConfigListCursor] =
    cursor.asListCursor match {
      case Right(list) =>
        if (list.size == size) Right(list)
        else cursor.failed(pureconfig.error.WrongSizeList(size, list.size))
      case left => left
    }

  /** [[tupleListCursor]] for the Scala 3 tuples which are not a `TupleN` (`EmptyTuple`, `H *: T`, more than 22
    * elements): like upstream's Scala 3 derivation, a `WrongSizeList` is reported at the list (whose origin differs
    * from the value's when HOCON built the list from an object with numeric keys).
    */
  def genericTupleListCursor(cursor: ConfigCursor, size: Int): Result[pureconfig.ConfigListCursor] =
    cursor.asListCursor match {
      case Right(list) =>
        if (list.size == size) Right(list)
        else list.failed(pureconfig.error.WrongSizeList(size, list.size))
      case left => left
    }

  /** Whether a tuple is read from its object representation (`{ _1 = ..., _2 = ... }`): like upstream's Shapeless
    * derivation, only when the value is not a list but is an object.
    */
  def isTupleAsObject(cursor: ConfigCursor): Boolean =
    cursor.asListCursor.isLeft && cursor.asObjectCursor.isRight

  /** `value` when `cursor` is an object (how upstream's derived reader of a case object reads), its failure otherwise.
    */
  def readObjectAs[A](cursor: ConfigCursor, value: A): Result[A] = cursor.asObjectCursor.map(_ => value)

  /** The failure upstream pureconfig's `FieldCoproductHint` reports for a discriminator value that names no subtype. */
  def unexpectedDiscriminatorValue(discriminatorCursor: ConfigCursor): ConfigReaderFailures =
    ConfigReaderFailures(
      discriminatorCursor.failureFor(
        pureconfig.generic.error.UnexpectedValueForFieldCoproductHint(discriminatorCursor.valueOpt.get)
      )
    )

  /** The failure upstream pureconfig's `FirstSuccessCoproductHint` reports when no subtype could be read. */
  def noValidCoproductOption(
      cursor: ConfigCursor,
      optionFailures: Seq[(String, ConfigReaderFailures)]
  ): ConfigReaderFailures =
    cursor.asConfigValue.fold(
      identity,
      v =>
        ConfigReaderFailures(cursor.failureFor(pureconfig.generic.error.NoValidCoproductOptionFound(v, optionFailures)))
    )

  /** [[noValidCoproductOption]] built from the failed results of every attempted subtype (in the order attempted). */
  def noValidCoproductOptionFromResults(
      cursor: ConfigCursor,
      options: List[String],
      results: List[Result[Any]]
  ): ConfigReaderFailures =
    noValidCoproductOption(
      cursor,
      options.zip(results).collect { case (option, Left(failures)) => (option, failures) }
    )

  /** Write a sealed-trait subtype with a discriminator field, the way upstream pureconfig's `FieldCoproductHint.to`
    * does: the discriminator comes first, a subtype value that already has the key, or is not an object, is rejected
    * with a `CoproductHintException`.
    */
  def addDiscriminatorField(discriminator: String, typeName: String, inner: ConfigValue): ConfigValue = inner match {
    case obj: com.typesafe.config.ConfigObject if obj.containsKey(discriminator) =>
      throw pureconfig.generic.error.CoproductHintException(
        pureconfig.error.CollidingKeys(discriminator, obj.get(discriminator))
      )
    case _: com.typesafe.config.ConfigObject => addDiscriminator(discriminator, typeName, inner)
    case other                               =>
      throw pureconfig.generic.error.CoproductHintException(
        WrongType(other.valueType, Set(com.typesafe.config.ConfigValueType.OBJECT))
      )
  }

  def liftStringError(cursor: ConfigCursor, msg: String): ConfigReaderFailures =
    ConfigReaderFailures(
      ConvertFailure(
        reason = CannotConvert(
          value = cursor.valueOpt.map(_.render).getOrElse(""),
          toType = "validated type",
          because = msg
        ),
        origin = cursor.origin,
        path = cursor.path
      )
    )

  /** A `CannotConvert` failure for a map key string (read by a key reader, which has no cursor of its own), without
    * path or origin: the derived map reader reports it under the key (see [[keyFailuresAtCursor]]).
    */
  def keyCannotConvert(key: String, toType: String, because: String): ConfigReaderFailures =
    ConfigReaderFailures(ConvertFailure(CannotConvert(key, toType, because), None, ""))

  /** The failures of a map key (read by a key reader, which has no cursor) reported at the map entry's cursor `cursor`
    * (whose path already ends with the key), like upstream's `genericMapReader` reports a key parse failure at the
    * entry (via `valueCur.failureFor`).
    */
  def keyFailuresAtCursor(cursor: ConfigCursor, failures: ConfigReaderFailures): ConfigReaderFailures = {
    val repathed = failures.toList.map {
      case f: ConvertFailure => f.copy(origin = cursor.origin, path = cursor.path)
      case other             => other
    }
    ConfigReaderFailures(repathed.head, repathed.tail*)
  }

  /** The failure for a map key string that names no case object of an enumeration (read with a derived
    * `KindlingsConfigKeyReader`), like [[EnumerationFailures.invalidEnumValue]] but without a cursor: the derived map
    * reader reports it under the key.
    */
  def decodeEnumKey[K](key: String, lookup: Map[String, K], typeName: String): Either[ConfigReaderFailures, K] =
    lookup.get(key).toRight(keyCannotConvert(key, typeName, "The value is not a valid enum option."))

  // --- Reader helpers ---

  /** Wrap a function as a [[ConfigReader]]. Used by the macro to materialise lambdas as standalone reader values when
    * needed.
    */
  def readerFromFn[A](read: ConfigCursor => Result[A]): ConfigReader[A] =
    new ConfigReader[A] {
      override def from(cur: ConfigCursor): Result[A] = read(cur)
    }

  /** Read a (possibly missing) field, falling back to the supplied default when the key is absent.
    */
  def readFieldWithDefault[A](
      obj: pureconfig.ConfigObjectCursor,
      key: String,
      reader: ConfigReader[A],
      default: => A
  ): Result[A] = {
    val cur = obj.atKeyOrUndefined(key)
    if (cur.isUndefined) Right(default)
    else reader.from(cur)
  }

  /** Read a required field. */
  def readRequiredField[A](
      obj: pureconfig.ConfigObjectCursor,
      key: String,
      reader: ConfigReader[A]
  ): Result[A] =
    obj.atKey(key).flatMap(reader.from)

  def readRequiredFieldWithSuggestions[A](
      obj: pureconfig.ConfigObjectCursor,
      key: String,
      reader: ConfigReader[A]
  ): Result[A] = {
    val keyCur = obj.atKeyOrUndefined(key)
    if (keyCur.isUndefined) Left(missingFieldFailureWithSuggestions(obj, key, obj.keys.toSet))
    else reader.from(keyCur)
  }

  /** Read a field that may be absent. The reader receives an `isUndefined` cursor when the key is missing, which lets
    * `Option[T]` readers turn it into `None` rather than failing.
    */
  def readOptionalKey[A](
      obj: pureconfig.ConfigObjectCursor,
      key: String,
      reader: ConfigReader[A]
  ): Result[A] =
    reader.from(obj.atKeyOrUndefined(key))

  /** Read a discriminator field's string value (used by sealed-trait readers). */
  def readDiscriminator(obj: pureconfig.ConfigObjectCursor, field: String): Result[String] =
    obj.atKey(field).flatMap(_.asString)

  /** Read a "single-key wrapping" sealed-trait encoding: `{"VariantName": { …fields… }}`. Returns the (typeName,
    * innerCursor) pair.
    */
  def readWrapped(obj: pureconfig.ConfigObjectCursor): Result[(String, ConfigCursor)] = {
    val keys = obj.keys.toList
    keys match {
      case key :: Nil =>
        obj.atKey(key).map(inner => (key, inner))
      case _ =>
        Left(
          ConfigReaderFailures(
            ConvertFailure(
              reason = WrongType(
                foundType = com.typesafe.config.ConfigValueType.OBJECT,
                expectedTypes = Set(com.typesafe.config.ConfigValueType.OBJECT)
              ),
              origin = None,
              path = obj.path
            )
          )
        )
    }
  }

  /** Build a [[ConfigReaderFailures]] reporting that no sealed-trait subtype matched the given discriminator value.
    */
  def failedToMatchSubtype(
      typeName: String,
      cur: ConfigCursor,
      knownSubtypes: List[String]
  ): ConfigReaderFailures =
    ConfigReaderFailures(
      ConvertFailure(
        reason = pureconfig.error.CannotConvert(
          value = typeName,
          toType = "one of [" + knownSubtypes.mkString(", ") + "]",
          because = s"Unknown subtype '$typeName'"
        ),
        origin = cur.origin,
        path = cur.path
      )
    )

  /** Sequence a list of decode results into an array. On any failure, returns the combined failures so users see every
    * problem at once instead of having to fix one field and re-run.
    */
  def sequenceResults(results: List[Result[Any]]): Result[Array[Any]] = {
    val arr = new Array[Any](results.size)
    var i = 0
    var combined: ConfigReaderFailures = null
    val iter = results.iterator
    while (iter.hasNext) {
      iter.next() match {
        case Right(v) =>
          arr(i) = v
        case Left(failures) =>
          combined =
            if (combined == null) failures
            else {
              val merged: Seq[pureconfig.error.ConfigReaderFailure] =
                combined.tail ++ Seq(failures.head) ++ failures.tail
              ConfigReaderFailures(combined.head, merged*)
            }
      }
      i += 1
    }
    if (combined == null) Right(arr) else Left(combined)
  }

  /** Build a [[ConfigReaderFailures]] for a missing required field, with candidate suggestions. */
  def missingFieldFailure(cur: ConfigCursor, key: String): ConfigReaderFailures =
    ConfigReaderFailures(
      ConvertFailure(
        reason = KeyNotFound(key, Set.empty),
        origin = cur.origin,
        path = cur.path
      )
    )

  def missingFieldFailureWithSuggestions(
      cur: ConfigCursor,
      key: String,
      availableKeys: Set[String]
  ): ConfigReaderFailures = {
    val candidates = suggestKeys(key, availableKeys)
    ConfigReaderFailures(
      ConvertFailure(
        reason = KeyNotFound(key, candidates),
        origin = cur.origin,
        path = cur.path
      )
    )
  }

  def suggestKeys(target: String, available: Set[String], maxSuggestions: Int = 3): Set[String] = {
    val threshold = math.max(2, target.length / 3)
    available
      .map(k => (k, levenshteinDistance(target.toLowerCase, k.toLowerCase)))
      .filter(_._2 <= threshold)
      .toList
      .sortBy(_._2)
      .take(maxSuggestions)
      .map(_._1)
      .toSet
  }

  private def levenshteinDistance(s: String, t: String): Int = {
    val m = s.length
    val n = t.length
    val prev = new Array[Int](n + 1)
    val curr = new Array[Int](n + 1)
    var j = 0
    while (j <= n) { prev(j) = j; j += 1 }
    var i = 1
    while (i <= m) {
      curr(0) = i
      j = 1
      while (j <= n) {
        val cost = if (s.charAt(i - 1) == t.charAt(j - 1)) 0 else 1
        curr(j) = math.min(math.min(curr(j - 1) + 1, prev(j) + 1), prev(j - 1) + cost)
        j += 1
      }
      System.arraycopy(curr, 0, prev, 0, n + 1)
      i += 1
    }
    prev(n)
  }

  /** Strict-mode check for `allowUnknownKeys = false`. After the decode result has been computed, this verifies that
    * the input object has no keys other than the ones the derivation expected. If unknown keys remain, the result is
    * replaced with a failure listing each one as a separate `UnknownKey` failure (matching upstream PureConfig's
    * `ProductHint.bottom` behaviour).
    */
  def checkUnknownKeys[A](
      cursor: ConfigCursor,
      result: Result[A],
      expectedKeys: Set[String],
      allowUnknownKeys: Boolean,
      discriminator: Option[String] = None
  ): Result[A] =
    if (allowUnknownKeys) result
    else {
      val allExpected = discriminator.fold(expectedKeys)(expectedKeys + _)
      cursor.asObjectCursor.flatMap { obj =>
        val unknown = obj.map.toList.collect {
          case (k, keyCur) if !allExpected.contains(k) =>
            keyCur.failureFor(pureconfig.error.UnknownKey(k))
        }
        unknown match {
          case Nil          => result
          case head :: tail => Left(ConfigReaderFailures(head, tail*))
        }
      }
    }

  /** Cast `Any` to `A` using a `ConfigReader[A]` purely as a type-inference hint. The reader is not invoked. This
    * avoids leaking path-dependent field types into `Expr.quote` on Scala 2.
    */
  @scala.annotation.nowarn("msg=unused explicit parameter")
  def unsafeCast[A](value: Any, reader: ConfigReader[A]): A = value.asInstanceOf[A]

  /** Read a list cursor and decode every item with the given reader, collecting into the builder produced by the
    * supplied factory.
    */
  def decodeCollectionWith[Item, Coll](
      cur: ConfigCursor,
      itemReader: ConfigReader[Item],
      factory: scala.collection.Factory[Item, Coll]
  ): Result[Coll] =
    cur.asListCursor.flatMap { listCur =>
      val builder = factory.newBuilder
      var failure: ConfigReaderFailures = null
      val iter = listCur.list.iterator
      while (iter.hasNext && failure == null)
        itemReader.from(iter.next()) match {
          case Right(item) => builder += item
          case Left(f)     => failure = f
        }
      if (failure != null) Left(failure)
      else Right(builder.result())
    }

  /** Read an object cursor and decode every value with the given reader, collecting into the builder produced by the
    * supplied factory. Map keys are always strings.
    */
  def decodeMapWith[V, M](
      cur: ConfigCursor,
      valueReader: ConfigReader[V],
      factory: scala.collection.Factory[(String, V), M]
  ): Result[M] =
    cur.asObjectCursor.flatMap { objCur =>
      val builder = factory.newBuilder
      var failure: ConfigReaderFailures = null
      val iter = objCur.map.iterator
      while (iter.hasNext && failure == null) {
        val (key, valCur) = iter.next()
        valueReader.from(valCur) match {
          case Right(value) => builder += ((key, value))
          case Left(f)      => failure = f
        }
      }
      if (failure != null) Left(failure)
      else Right(builder.result())
    }

  // --- Writer helpers ---

  /** Build a `ConfigValue` from `(name, value)` pairs (object encoding). */
  def writeFields(fields: List[(String, ConfigValue)]): ConfigValue = {
    val map = new java.util.LinkedHashMap[String, ConfigValue]()
    fields.foreach { case (k, v) => map.put(k, v) }
    ConfigValueFactory.fromMap(map)
  }

  /** Like [[writeFields]], but omits the fields whose value is `null` (the macro's marker for an empty `Option`, which
    * upstream pureconfig omits via `WritesMissingKeys`).
    */
  def writeFieldsOmittingMissing(fields: List[(String, ConfigValue)]): ConfigValue = {
    val map = new java.util.LinkedHashMap[String, ConfigValue]()
    fields.foreach { case (k, v) => if (v != null) { val _ = map.put(k, v) } }
    ConfigValueFactory.fromMap(map)
  }

  /** Puts a field into the map of an object being written (one statement per field in derived writers). */
  def putField(fields: java.util.LinkedHashMap[String, ConfigValue], key: String, value: ConfigValue): Unit = {
    val _ = fields.put(key, value)
  }

  /** Puts a field written by a summoned `writer` (one statement per field in derived writers). Like upstream's derived
    * writers, a `WritesMissingKeys` writer (e.g. upstream's `Option` writer) decides whether the key is written at all.
    */
  def putFieldWith[A](
      fields: java.util.LinkedHashMap[String, ConfigValue],
      key: String,
      writer: ConfigWriter[A],
      value: A
  ): Unit = writer match {
    case w: pureconfig.WritesMissingKeys[A @unchecked] =>
      w.toOpt(value) match {
        case Some(v) => val _ = fields.put(key, v)
        case None    => ()
      }
    case w => val _ = fields.put(key, w.to(value))
  }

  /** Adds an element to the list a tuple is written as. */
  def addElement(elements: java.util.ArrayList[ConfigValue], value: ConfigValue): Unit = {
    val _ = elements.add(value)
  }

  /** The list of the elements added by [[addElement]] (upstream writes tuples as lists). */
  def elementsToList(elements: java.util.ArrayList[ConfigValue]): ConfigValue =
    ConfigValueFactory.fromIterable(elements)

  /** The object of the fields put by [[putField]]. */
  def fieldsToObject(fields: java.util.LinkedHashMap[String, ConfigValue]): ConfigValue =
    ConfigValueFactory.fromMap(fields)

  /** Wrap a value with a single-key parent object: `{"TypeName": inner}`. */
  def wrapWithTypeName(typeName: String, inner: ConfigValue): ConfigValue = {
    val map = new java.util.LinkedHashMap[String, ConfigValue]()
    map.put(typeName, inner)
    ConfigValueFactory.fromMap(map)
  }

  /** Add a `discriminator -> typeName` pair to the front of `inner` (object encoding). If `inner` is not an object,
    * wrap it under a "value" key as a fallback.
    */
  def addDiscriminator(discriminator: String, typeName: String, inner: ConfigValue): ConfigValue = {
    val map = new java.util.LinkedHashMap[String, ConfigValue]()
    map.put(discriminator, ConfigValueFactory.fromAnyRef(typeName))
    inner match {
      case obj: com.typesafe.config.ConfigObject =>
        obj.entrySet().iterator().asScala.foreach { e =>
          map.put(e.getKey, e.getValue)
        }
      case other =>
        map.put("value", other)
    }
    ConfigValueFactory.fromMap(map)
  }

  /** Encode a singleton object as a string scalar. */
  def writeEnumAsString(typeName: String): ConfigValue =
    ConfigValueFactory.fromAnyRef(typeName)

  /** Encode an iterable into a `ConfigList`. */
  def writeIterable[A](items: Iterable[A], writer: A => ConfigValue): ConfigValue = {
    val javaList = new java.util.ArrayList[ConfigValue](items.size)
    items.foreach(a => javaList.add(writer(a)))
    ConfigValueFactory.fromIterable(javaList)
  }

  /** Encode a map (string-keyed) into a `ConfigObject`. */
  def writeMap[V](pairs: Iterable[(String, V)], writer: V => ConfigValue): ConfigValue = {
    val map = new java.util.LinkedHashMap[String, ConfigValue]()
    pairs.foreach { case (k, v) => map.put(k, writer(v)) }
    ConfigValueFactory.fromMap(map)
  }

  /** Encode an iterable of pairs into a `ConfigObject` via a `P => (String, ConfigValue)` extractor. */
  def writeMappedPairs[P](pairs: Iterable[P], toPair: P => (String, ConfigValue)): ConfigValue = {
    val map = new java.util.LinkedHashMap[String, ConfigValue]()
    pairs.foreach { p =>
      val (k, v) = toPair(p)
      map.put(k, v)
    }
    ConfigValueFactory.fromMap(map)
  }

  // --- Convert combiner ---

  def configConvert[A](
      r: ConfigReader[A],
      w: ConfigWriter[A]
  ): hearth.kindlings.pureconfigderivation.KindlingsConfigConvert[A] =
    new hearth.kindlings.pureconfigderivation.KindlingsConfigConvert[A] {
      override def from(cur: ConfigCursor): Result[A] = r.from(cur)
      override def to(a: A): ConfigValue = w.to(a)
    }

  // --- Singleton helpers ---

  /** A constant empty object cursor used as the cursor for singleton case objects. */
  val emptyConfigObject: ConfigValue = ConfigValueFactory.fromMap(new java.util.LinkedHashMap[String, AnyRef]())
}
