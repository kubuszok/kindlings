package hearth.kindlings.sconfigderivation.internal.runtime

import hearth.kindlings.sconfigderivation.{ConfigDecodingError, ConfigReader, ConfigWriter}
import org.ekrich.config.{ConfigList, ConfigObject, ConfigRenderOptions, ConfigValue, ConfigValueFactory, ConfigValueType}

import scala.collection.Factory
import scala.jdk.CollectionConverters.*

object SConfigDerivationUtils {

  // --- Reader helpers ---

  def readerFromFn[A](read: ConfigValue => Either[ConfigDecodingError, A]): ConfigReader[A] =
    new ConfigReader[A] {
      override def from(value: ConfigValue): Either[ConfigDecodingError, A] = read(value)
    }

  /** Read a value as a `ConfigObject`, failing with `WrongType` otherwise. */
  def asObject(value: ConfigValue): Either[ConfigDecodingError, ConfigObject] =
    value.valueType match {
      case ConfigValueType.OBJECT => Right(value.asInstanceOf[ConfigObject])
      case other                  =>
        Left(ConfigDecodingError.WrongType(Nil, ConfigValueType.OBJECT.toString, other.toString))
    }

  /** Read a value as a `ConfigList`, failing with `WrongType` otherwise. */
  def asList(value: ConfigValue): Either[ConfigDecodingError, ConfigList] =
    value.valueType match {
      case ConfigValueType.LIST => Right(value.asInstanceOf[ConfigList])
      case other                =>
        Left(ConfigDecodingError.WrongType(Nil, ConfigValueType.LIST.toString, other.toString))
    }

  /** Read a value as a `String`, failing with `WrongType` otherwise. */
  def asString(value: ConfigValue): Either[ConfigDecodingError, String] =
    value.valueType match {
      case ConfigValueType.STRING => Right(value.unwrapped.asInstanceOf[String])
      case other                  =>
        Left(ConfigDecodingError.WrongType(Nil, ConfigValueType.STRING.toString, other.toString))
    }

  /** Read a required field from an object. */
  def readRequiredField(obj: ConfigObject, key: String): Either[ConfigDecodingError, ConfigValue] = {
    val v = obj.get(key)
    if (v == null) Left(ConfigDecodingError.Missing(Nil, key))
    else Right(v)
  }

  /** Read an optional field from an object. Returns `null`-shaped ConfigValue if missing. */
  def readOptionalField(obj: ConfigObject, key: String): ConfigValue = {
    val v = obj.get(key)
    if (v == null) ConfigValueFactory.fromAnyRef(null) else v
  }

  /** Read a discriminator field's string value. */
  def readDiscriminator(obj: ConfigObject, field: String): Either[ConfigDecodingError, String] =
    readRequiredField(obj, field).flatMap(asString)

  /** Read a "single-key wrapping" sealed-trait encoding: `{"VariantName": { …fields… }}`. */
  def readWrapped(obj: ConfigObject): Either[ConfigDecodingError, (String, ConfigValue)] = {
    val keys = obj.keySet().iterator().asScala.toList
    keys match {
      case key :: Nil => Right((key, obj.get(key)))
      case _          =>
        Left(
          ConfigDecodingError.CannotConvert(
            Nil,
            s"Expected a single-key wrapping object but got keys: ${keys.mkString(", ")}"
          )
        )
    }
  }

  def failedToMatchSubtype(
      typeName: String,
      knownSubtypes: List[String]
  ): ConfigDecodingError =
    ConfigDecodingError.CannotConvert(
      Nil,
      s"Unknown subtype '$typeName'. Expected one of: ${knownSubtypes.mkString(", ")}"
    )

  def sequenceResults(results: List[Either[ConfigDecodingError, Any]]): Either[ConfigDecodingError, Array[Any]] = {
    val arr = new Array[Any](results.size)
    var i = 0
    var failure: ConfigDecodingError = null
    val iter = results.iterator
    while (iter.hasNext) {
      iter.next() match {
        case Right(v) => arr(i) = v
        case Left(e)  =>
          failure = if (failure == null) e else ConfigDecodingError.merge(failure, e)
      }
      i += 1
    }
    if (failure != null) Left(failure) else Right(arr)
  }

  class CollectionBuildException(val error: ConfigDecodingError)
      extends RuntimeException("sconfig collection decoding error")

  /** Read a list value into a custom collection via the given item reader and factory. */
  def decodeCollectionWith[Item, Coll](
      value: ConfigValue,
      itemReader: ConfigReader[Item],
      factory: Factory[Item, Coll]
  ): Either[ConfigDecodingError, Coll] = asList(value).flatMap { list =>
    val builder = factory.newBuilder
    var failure: ConfigDecodingError = null
    val iter = list.iterator()
    while (iter.hasNext && failure == null)
      itemReader.from(iter.next()) match {
        case Right(item) => builder += item
        case Left(e)     => failure = e
      }
    if (failure != null) Left(failure) else Right(builder.result())
  }

  /** The `ConfigValue` of a HOCON object key (object keys are always strings), to read a non-`String` map key with its
    * `ConfigReader` from the key as a string value.
    */
  def stringValue(s: String): ConfigValue = ConfigValueFactory.fromAnyRef(s)

  /** The object key for a map entry whose key was written with its `ConfigWriter`: the string itself when the writer
    * wrote a string (the usual case: value types over `String`, enums of case objects encoded as strings), the
    * unwrapped value's `toString` otherwise (a number or boolean key). An object or a list cannot be an object key and
    * is rejected.
    */
  def keyToString(value: ConfigValue): String =
    value.valueType match {
      case ConfigValueType.OBJECT | ConfigValueType.LIST =>
        throw new IllegalArgumentException(
          s"A map key was written as a ${value.valueType} (${value.render(ConfigRenderOptions.concise)}); " +
            "only keys whose ConfigWriter writes a scalar (a string, number or boolean) can be object keys."
        )
      case _ =>
        val unwrapped = value.unwrapped
        if (unwrapped == null) "null" else unwrapped.toString
    }

  /** Read an object value into a custom map collection via the given value reader and factory. */
  def decodeMapWith[V, M](
      value: ConfigValue,
      valueReader: ConfigReader[V],
      factory: Factory[(String, V), M]
  ): Either[ConfigDecodingError, M] = asObject(value).flatMap { obj =>
    val builder = factory.newBuilder
    var failure: ConfigDecodingError = null
    val iter = obj.entrySet().iterator().asScala
    while (iter.hasNext && failure == null) {
      val entry = iter.next()
      valueReader.from(entry.getValue) match {
        case Right(v) => builder += ((entry.getKey, v))
        case Left(e)  => failure = e.withParentPath(entry.getKey)
      }
    }
    if (failure != null) Left(failure) else Right(builder.result())
  }

  @scala.annotation.nowarn("msg=unused explicit parameter")
  def unsafeCast[A](value: Any, reader: ConfigReader[A]): A = value.asInstanceOf[A]

  /** Strict-mode check for `allowUnknownKeys = false`. After the decode result has been computed, this verifies that
    * the input object has no keys other than the ones the derivation expected. If unknown keys remain, the result is
    * replaced with a failure (mirrors PureConfig's `ProductHint.bottom`).
    */
  def checkUnknownKeys[A](
      cursor: ConfigValue,
      result: Either[ConfigDecodingError, A],
      expectedKeys: Set[String],
      allowUnknownKeys: Boolean
  ): Either[ConfigDecodingError, A] =
    if (allowUnknownKeys) result
    else
      asObject(cursor).flatMap { obj =>
        val unknown: List[String] = obj.entrySet.iterator.asScala
          .map(_.getKey)
          .toList
          .filterNot(expectedKeys.contains)
        unknown match {
          case Nil          => result
          case head :: Nil  => Left(ConfigDecodingError.UnknownKey(Nil, head))
          case head :: tail =>
            Left(
              ConfigDecodingError.Multiple(
                hearth.fp.data.NonEmptyList(
                  ConfigDecodingError.UnknownKey(Nil, head),
                  tail.map(k => ConfigDecodingError.UnknownKey(Nil, k))
                )
              )
            )
        }
      }

  // --- Upstream PureConfig semantics (failure accumulation, paths, coproduct hints) ---

  /** Collects the failures of every item of a collection / value of a map, so that (like upstream PureConfig's
    * `mapList` / `mapObject`) all of them are reported, not only the first one.
    */
  final class FailureAccumulator {
    private var failures: ConfigDecodingError = null
    def add(e: ConfigDecodingError): Unit = failures =
      if (failures == null) e else ConfigDecodingError.merge(failures, e)
    def isEmpty: Boolean = failures == null
    def throwIfAny(): Unit = if (failures != null) throw new CollectionBuildException(failures)
  }

  /** Read the field `key` of `obj` the way upstream PureConfig does: the value's failures are reported under `key`; a
    * missing key is passed (as `null`) to readers that read missing keys (`readsMissingKeys`, e.g. `Option` fields, or
    * a [[hearth.kindlings.sconfigderivation.ReadsMissingKeys]] reader), and reported as `KeyNotFound` (with upstream's
    * candidate keys) at `obj` otherwise.
    */
  /** Read the value found under `key` (as [[readField]] does once it found it): its failures are reported under the
    * key.
    */
  def readFieldValue[A](value: ConfigValue, key: String, reader: ConfigReader[A]): Either[ConfigDecodingError, A] =
    reader.from(value) match {
      case Left(e) => Left(e.withParentPath(key))
      case right   => right
    }

  /** `failure` (`null` when no field has failed yet) merged with the failure of a field's `result`: the merge of
    * [[combineFailures]], one field at a time (generated code merges each field's result as it is read).
    */
  def mergeFailure(failure: ConfigDecodingError, result: Either[ConfigDecodingError, Any]): ConfigDecodingError =
    result match {
      case Left(e) => if (failure == null) e else ConfigDecodingError.merge(failure, e)
      case _       => failure
    }

  /** The failures of `results` merged in order (as [[sequenceResults]] merges them); there is at least one. */
  def combineFailures(results: List[Either[ConfigDecodingError, Any]]): ConfigDecodingError = {
    var failure: ConfigDecodingError = null
    val iter = results.iterator
    while (iter.hasNext)
      iter.next() match {
        case Left(e) => failure = if (failure == null) e else ConfigDecodingError.merge(failure, e)
        case _       => ()
      }
    failure
  }

  def readField[A](
      obj: ConfigObject,
      key: String,
      reader: ConfigReader[A],
      readsMissingKeys: Boolean
  ): Either[ConfigDecodingError, A] = {
    val v = obj.get(key)
    if (v != null || readsMissingKeys || reader.isInstanceOf[hearth.kindlings.sconfigderivation.ReadsMissingKeys])
      reader.from(v) match {
        case Left(e) => Left(e.withParentPath(key))
        case right   => right
      }
    else Left(ConfigDecodingError.KeyNotFound.forKeys(key, obj.keySet().asScala))
  }

  /** The `UnknownKey` failures (each at its key) upstream PureConfig's `ProductHint.bottom` reports for the keys of
    * `obj` that are not `usedKeys`, combined after the field failures of `result`.
    */
  def withUnknownKeys[A](
      obj: ConfigObject,
      result: Either[ConfigDecodingError, A],
      usedKeys: Set[String]
  ): Either[ConfigDecodingError, A] = {
    val unknown = obj.keySet().iterator().asScala.filterNot(usedKeys.contains).toList
    unknown match {
      case Nil  => result
      case keys =>
        val unknownFailures: ConfigDecodingError =
          keys
            .map(k => ConfigDecodingError.UnknownKey(List(k), k): ConfigDecodingError)
            .reduce(ConfigDecodingError.merge)
        result match {
          case Left(e) => Left(ConfigDecodingError.merge(e, unknownFailures))
          case _       => Left(unknownFailures)
        }
    }
  }

  /** Read the discriminator field of `obj` (upstream `FieldCoproductHint`): `KeyNotFound` when missing, the value's
    * failure under the field when it is not a string.
    */
  def readDiscriminatorField(obj: ConfigObject, field: String): Either[ConfigDecodingError, String] = {
    val v = obj.get(field)
    if (v == null) Left(ConfigDecodingError.KeyNotFound.forKeys(field, obj.keySet().asScala))
    else asString(v).left.map(_.withParentPath(field))
  }

  /** The failure upstream PureConfig's `FieldCoproductHint` reports for a discriminator value that names no subtype. */
  def unexpectedDiscriminatorValue(obj: ConfigObject, field: String): ConfigDecodingError =
    ConfigDecodingError.UnexpectedValueForFieldCoproductHint(List(field), obj.get(field))

  /** The failure for a string that names no case object of an enumeration (a sealed family of case objects read as
    * strings without a discriminator), like upstream's `EnumConfigReader`.
    */
  def invalidEnumValue(value: String, typeName: String): ConfigDecodingError =
    ConfigDecodingError.CannotConvert(
      Nil,
      s"Cannot convert '$value' to $typeName: The value is not a valid enum option."
    )

  /** `value` when `config` is an object (how upstream's derived reader of a case object reads), its failure otherwise.
    */
  def readObjectAs[A](config: ConfigValue, value: A): Either[ConfigDecodingError, A] = asObject(config).map(_ => value)

  /** [[readerFromFn]] for a derived reader of an `Option`: like the built-in `Option` reader, it reads missing keys. */
  def readerFromFnReadingMissingKeys[A](read: ConfigValue => Either[ConfigDecodingError, A]): ConfigReader[A] =
    new ConfigReader[A] with hearth.kindlings.sconfigderivation.ReadsMissingKeys {
      override def from(value: ConfigValue): Either[ConfigDecodingError, A] = read(value)
    }

  /** Reads a type without fields (a case object) the way upstream PureConfig's derived reader does: the value must be
    * an object and, when unknown keys are not allowed, every key of it is reported as an `UnknownKey`.
    */
  def readEmptyProduct[A](config: ConfigValue, value: A, allowUnknownKeys: Boolean): Either[ConfigDecodingError, A] =
    asObject(config) match {
      case Right(obj) => if (allowUnknownKeys) Right(value) else withUnknownKeys[A](obj, Right(value), Set.empty)
      case Left(e)    => Left(e)
    }

  /** `value`, unless unknown keys are not allowed and `config` is an object with keys (each an `UnknownKey`). */
  def checkNoKeys[A](config: ConfigValue, value: A, allowUnknownKeys: Boolean): Either[ConfigDecodingError, A] =
    if (allowUnknownKeys || config == null || config.valueType != ConfigValueType.OBJECT) Right(value)
    else withUnknownKeys[A](config.asInstanceOf[ConfigObject], Right(value), Set.empty)

  /** The list a tuple of `size` elements is read from (upstream PureConfig reads tuples from lists): `WrongType` when
    * the value is not a list, `WrongSizeList` when its size differs.
    */
  def tupleList(config: ConfigValue, size: Int): Either[ConfigDecodingError, ConfigList] =
    asList(config) match {
      case Right(list) =>
        if (list.size == size) Right(list)
        else Left(ConfigDecodingError.WrongSizeList(Nil, size, list.size))
      case left => left
    }

  /** Whether a tuple is read from its object representation (`{ _1 = ..., _2 = ... }`): like upstream PureConfig's
    * Scala 2 derivation, when the value is not a list but is an object.
    */
  def isTupleAsObject(config: ConfigValue): Boolean =
    config != null && config.valueType == ConfigValueType.OBJECT

  /** Reads the element `index` of a tuple's list: its failures are reported under the index. */
  def readElement[A](list: ConfigList, index: Int, reader: ConfigReader[A]): Either[ConfigDecodingError, A] =
    reader.from(list.get(index)) match {
      case Left(e) => Left(e.withParentPath(index.toString))
      case right   => right
    }

  /** Puts a field written by a summoned `writer` (one statement per field in derived writers). Like upstream
    * PureConfig's derived writers, a `WritesMissingKeys` writer (e.g. the built-in `Option` writer) decides whether the
    * key is written at all.
    */
  def putFieldWith[A](
      fields: java.util.LinkedHashMap[String, ConfigValue],
      key: String,
      writer: ConfigWriter[A],
      value: A
  ): Unit = writer match {
    case w: hearth.kindlings.sconfigderivation.WritesMissingKeys[A @unchecked] =>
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

  /** The list of the elements added by [[addElement]] (upstream PureConfig writes tuples as lists). */
  def elementsToList(elements: java.util.ArrayList[ConfigValue]): ConfigValue =
    ConfigValueFactory.fromIterable(elements)

  /** The failure upstream `FirstSuccessCoproductHint` reports when no subtype could be read:
    * `NoValidCoproductOptionFound` with the failed results of every attempted subtype (in the order attempted).
    */
  def noValidCoproductOptionFromResults(
      value: ConfigValue,
      options: List[String],
      results: List[Either[ConfigDecodingError, Any]]
  ): ConfigDecodingError =
    ConfigDecodingError.NoValidCoproductOptionFound(
      Nil,
      value,
      options.zip(results).collect { case (option, Left(failure)) => (option, failure) }
    )

  /** Write a sealed-trait subtype with a discriminator field, the way upstream PureConfig's `FieldCoproductHint.to`
    * does: the discriminator comes first; a subtype value that already has the key, or is not an object, is rejected
    * with a `CoproductHintException`.
    */
  def addDiscriminatorField(discriminator: String, typeName: String, inner: ConfigValue): ConfigValue = inner match {
    case obj: ConfigObject if obj.containsKey(discriminator) =>
      throw hearth.kindlings.sconfigderivation.CoproductHintException(
        ConfigDecodingError.CollidingKeys(Nil, discriminator, obj.get(discriminator))
      )
    case _: ConfigObject => addDiscriminator(discriminator, typeName, inner)
    case other           =>
      throw hearth.kindlings.sconfigderivation.CoproductHintException(
        ConfigDecodingError.WrongType(Nil, ConfigValueType.OBJECT.toString, other.valueType.toString)
      )
  }

  /** Like [[writeFields]], but omits the fields whose value is `null` (the macro's marker for an empty `Option`, which
    * upstream PureConfig omits via `WritesMissingKeys`).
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

  /** The object of the fields put by [[putField]]. */
  def fieldsToObject(fields: java.util.LinkedHashMap[String, ConfigValue]): ConfigValue =
    ConfigValueFactory.fromMap(fields)

  // --- Writer helpers ---

  def writeFields(fields: List[(String, ConfigValue)]): ConfigValue = {
    val map = new java.util.LinkedHashMap[String, ConfigValue]()
    fields.foreach { case (k, v) => map.put(k, v) }
    ConfigValueFactory.fromMap(map)
  }

  def wrapWithTypeName(typeName: String, inner: ConfigValue): ConfigValue = {
    val map = new java.util.LinkedHashMap[String, ConfigValue]()
    map.put(typeName, inner)
    ConfigValueFactory.fromMap(map)
  }

  def addDiscriminator(discriminator: String, typeName: String, inner: ConfigValue): ConfigValue = {
    val map = new java.util.LinkedHashMap[String, ConfigValue]()
    map.put(discriminator, ConfigValueFactory.fromAnyRef(typeName))
    inner match {
      case obj: ConfigObject =>
        obj.entrySet().iterator().asScala.foreach { e =>
          map.put(e.getKey, e.getValue)
        }
      case other =>
        map.put("value", other)
    }
    ConfigValueFactory.fromMap(map)
  }

  def writeEnumAsString(typeName: String): ConfigValue =
    ConfigValueFactory.fromAnyRef(typeName)

  def writeIterable[A](items: Iterable[A], writer: A => ConfigValue): ConfigValue = {
    val list = new java.util.ArrayList[ConfigValue](items.size)
    items.foreach(a => list.add(writer(a)))
    ConfigValueFactory.fromIterable(list)
  }

  def writeMappedPairs[P](pairs: Iterable[P], toPair: P => (String, ConfigValue)): ConfigValue = {
    val map = new java.util.LinkedHashMap[String, ConfigValue]()
    pairs.foreach { p =>
      val (k, v) = toPair(p)
      map.put(k, v)
    }
    ConfigValueFactory.fromMap(map)
  }

  // --- Codec combiner ---

  def configCodec[A](
      r: ConfigReader[A],
      w: ConfigWriter[A]
  ): hearth.kindlings.sconfigderivation.ConfigCodec[A] =
    new hearth.kindlings.sconfigderivation.ConfigCodec[A] {
      override def from(value: ConfigValue): Either[ConfigDecodingError, A] = r.from(value)
      override def to(value: A): ConfigValue = w.to(value)
    }

  /** Constant empty object used for singleton case-object encoding. */
  val emptyConfigObject: ConfigValue = ConfigValueFactory.fromMap(new java.util.LinkedHashMap[String, AnyRef]())

  /** Lift a String error into a `ConfigDecodingError.CannotConvert`. */
  def liftStringError(msg: String): ConfigDecodingError =
    ConfigDecodingError.CannotConvert(Nil, msg)
}
