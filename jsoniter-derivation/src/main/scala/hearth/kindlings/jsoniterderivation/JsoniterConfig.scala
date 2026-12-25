package hearth.kindlings.jsoniterderivation

// NOTE on default differences from jsoniter-scala's CodecMakerConfig:
//
// Several defaults intentionally differ from upstream to provide less surprising behavior
// out of the box. Users migrating from jsoniter-scala's `make` macro should review these:
//
// | Config field            | jsoniter-scala   | Kindlings        | Rationale                                      |
// |-------------------------|------------------|------------------|-------------------------------------------------|
// | transientDefault        | true             | false            | All fields present in output by default;        |
// |                         |                  |                  | avoids silent field omission surprising users.  |
// | transientEmpty          | true             | false            | Empty collections are emitted by default;       |
// |                         |                  |                  | opt-in via withTransientEmpty.                  |
// | transientNone           | true             | false            | None fields are emitted (as null) by default;   |
// |                         |                  |                  | opt-in via withTransientNone.                   |
// | checkFieldDuplication   | true             | false            | Permissive parsing by default; opt-in to strict |
// |                         |                  |                  | duplicate rejection when needed.                |
// | discriminatorFieldName  | Some("type")     | None             | Wrapper-style ADT encoding by default; explicit |
// |                         |                  |                  | opt-in to discriminator field via                |
// |                         |                  |                  | withDiscriminator("type").                       |
// | mapMaxInsertNumber      | 1024             | Int.MaxValue     | No map size limit by default; set explicitly    |
// |                         |                  |                  | via withMapMaxInsertNumber for DoS protection.  |
// | setMaxInsertNumber      | 1024             | Int.MaxValue     | No set size limit by default (only sets are     |
// |                         |                  |                  | limited, as upstream); set explicitly via        |
// |                         |                  |                  | withSetMaxInsertNumber for DoS protection.       |
final case class JsoniterConfig(
    fieldNameMapper: String => String = identity,
    // As in jsoniter-scala: receives the fully-qualified name of the leaf class/object (e.g. `pkg.Outer.Leaf`); the
    // default keeps its simple name.
    adtLeafClassNameMapper: String => String = JsoniterConfig.simpleClassName,
    // NOTE: jsoniter-scala defaults to Some("type"); Kindlings defaults to None (wrapper-style encoding).
    // Use .withDiscriminator("type") to match jsoniter-scala behavior.
    discriminatorFieldName: Option[String] = None,
    skipUnexpectedFields: Boolean = true,
    enumAsStrings: Boolean = false,
    mapAsArray: Boolean = false,
    isStringified: Boolean = false,
    decodingOnly: Boolean = false,
    encodingOnly: Boolean = false,
    circeLikeObjectEncoding: Boolean = false,
    useScalaEnumValueId: Boolean = false,
    // NOTE: jsoniter-scala defaults to true; Kindlings defaults to false so that all fields
    // (including those equal to their default value) are present in output by default.
    transientDefault: Boolean = false,
    transientEmpty: Boolean = false,
    transientNone: Boolean = false,
    requireCollectionFields: Boolean = false,
    requireDefaultFields: Boolean = false,
    // NOTE: jsoniter-scala defaults to true; Kindlings defaults to false for permissive parsing.
    // Use .withCheckFieldDuplication to reject duplicate JSON keys.
    checkFieldDuplication: Boolean = false,
    bigDecimalPrecision: Int = 34,
    bigDecimalScaleLimit: Int = 6178,
    bigDecimalDigitsLimit: Int = 308,
    // NOTE: jsoniter-scala defaults to 1024; Kindlings defaults to Int.MaxValue (no limit).
    // Set explicitly via .withMapMaxInsertNumber(1024) for DoS protection.
    mapMaxInsertNumber: Int = Int.MaxValue,
    // NOTE: jsoniter-scala defaults to 1024; Kindlings defaults to Int.MaxValue (no limit).
    // Set explicitly via .withSetMaxInsertNumber(1024) for DoS protection.
    setMaxInsertNumber: Int = Int.MaxValue,
    bitSetValueLimit: Int = 1024,
    javaEnumValueNameMapper: String => String = identity,
    skipNestedOptionValues: Boolean = false,
    alwaysEmitDiscriminator: Boolean = false,
    inlineOneValueClasses: Boolean = false,
    // As in jsoniter-scala: when `false`, the discriminator field may appear anywhere in the object (the decoder marks the
    // object start, finds the discriminator and re-reads the object from the mark).
    requireDiscriminatorFirst: Boolean = true,
    // As in jsoniter-scala: the digit limit of decoded `BigInt`s (DoS protection).
    bigIntDigitsLimit: Int = 308,
    // As in jsoniter-scala: `scala.transient` on a field works like `@transientField`. Honoured when the config is known
    // at compile time (a runtime config cannot change which fields a codec has).
    scalaTransientSupport: Boolean = false,
    // As in jsoniter-scala: fields with `null` values are not written.
    transientNull: Boolean = false,
    // As in jsoniter-scala (`true`): an empty JSON array/object (`[]`/`{}`) for a collection/map field with a default
    // value decodes as that default. Kindlings-only `false` (`withEmptyCollectionsAsEmpty`): it decodes as an empty
    // collection/map, so that values with empty collections round-trip with Kindlings' write-everything defaults.
    emptyCollectionsAsDefault: Boolean = true
) {

  // As in jsoniter-scala, the name mappers may be partial functions: names they are not defined at stay unchanged
  // (`withFieldNameMapper { case "a" => "b" }`).
  def withFieldNameMapper(f: String => String): JsoniterConfig = copy(fieldNameMapper = JsoniterConfig.totalize(f))
  def withFieldNameMapper(f: PartialFunction[String, String]): JsoniterConfig =
    copy(fieldNameMapper = JsoniterConfig.totalize(f))
  def withAdtLeafClassNameMapper(f: String => String): JsoniterConfig =
    copy(adtLeafClassNameMapper = JsoniterConfig.totalize(f))
  def withAdtLeafClassNameMapper(f: PartialFunction[String, String]): JsoniterConfig =
    copy(adtLeafClassNameMapper = JsoniterConfig.totalize(f))
  def withSnakeCaseFieldNames: JsoniterConfig = copy(fieldNameMapper = JsoniterConfig.enforce_snake_case)
  def withKebabCaseFieldNames: JsoniterConfig = copy(fieldNameMapper = JsoniterConfig.`enforce-kebab-case`)
  def withPascalCaseFieldNames: JsoniterConfig = copy(fieldNameMapper = JsoniterConfig.EnforcePascalCase)
  def withScreamingSnakeCaseFieldNames: JsoniterConfig =
    copy(fieldNameMapper = JsoniterConfig.screamingSnakeCase)
  def withSnakeCaseAdtLeafClassNames: JsoniterConfig =
    copy(adtLeafClassNameMapper = JsoniterConfig.simpleClassName.andThen(JsoniterConfig.enforce_snake_case))
  def withKebabCaseAdtLeafClassNames: JsoniterConfig =
    copy(adtLeafClassNameMapper = JsoniterConfig.simpleClassName.andThen(JsoniterConfig.`enforce-kebab-case`))
  def withDiscriminator(field: String): JsoniterConfig = copy(discriminatorFieldName = Some(field))

  /** jsoniter-scala's `withDiscriminatorFieldName`: `None` for wrapper-style ADTs. */
  def withDiscriminatorFieldName(field: Option[String]): JsoniterConfig = copy(discriminatorFieldName = field)
  def withSkipUnexpectedFields(skip: Boolean): JsoniterConfig = copy(skipUnexpectedFields = skip)
  def withEnumAsStrings: JsoniterConfig = copy(enumAsStrings = true)
  def withMapAsArray: JsoniterConfig = copy(mapAsArray = true)
  def withStringified: JsoniterConfig = copy(isStringified = true)
  def withDecodingOnly: JsoniterConfig = copy(decodingOnly = true)
  def withEncodingOnly: JsoniterConfig = copy(encodingOnly = true)
  def withCirceLikeObjectEncoding: JsoniterConfig = copy(circeLikeObjectEncoding = true)
  def withUseScalaEnumValueId: JsoniterConfig = copy(useScalaEnumValueId = true)
  def withTransientDefault: JsoniterConfig = copy(transientDefault = true)
  def withTransientEmpty: JsoniterConfig = copy(transientEmpty = true)
  def withTransientNone: JsoniterConfig = copy(transientNone = true)
  def withRequireCollectionFields: JsoniterConfig = copy(requireCollectionFields = true)
  def withRequireDefaultFields: JsoniterConfig = copy(requireDefaultFields = true)
  def withCheckFieldDuplication: JsoniterConfig = copy(checkFieldDuplication = true)
  def withBigDecimalPrecision(precision: Int): JsoniterConfig = copy(bigDecimalPrecision = precision)
  def withBigDecimalScaleLimit(scaleLimit: Int): JsoniterConfig =
    copy(bigDecimalScaleLimit = scaleLimit)
  def withBigDecimalDigitsLimit(digitsLimit: Int): JsoniterConfig =
    copy(bigDecimalDigitsLimit = digitsLimit)
  def withMapMaxInsertNumber(max: Int): JsoniterConfig = copy(mapMaxInsertNumber = max)
  def withSetMaxInsertNumber(max: Int): JsoniterConfig = copy(setMaxInsertNumber = max)
  def withBitSetValueLimit(limit: Int): JsoniterConfig = copy(bitSetValueLimit = limit)
  def withJavaEnumValueNameMapper(f: String => String): JsoniterConfig =
    copy(javaEnumValueNameMapper = JsoniterConfig.totalize(f))
  def withJavaEnumValueNameMapper(f: PartialFunction[String, String]): JsoniterConfig =
    copy(javaEnumValueNameMapper = JsoniterConfig.totalize(f))
  def withSkipNestedOptionValues: JsoniterConfig = copy(skipNestedOptionValues = true)
  def withAlwaysEmitDiscriminator: JsoniterConfig = copy(alwaysEmitDiscriminator = true)
  def withInlineOneValueClasses: JsoniterConfig = copy(inlineOneValueClasses = true)
  def withRequireDiscriminatorFirst(require: Boolean): JsoniterConfig = copy(requireDiscriminatorFirst = require)
  def withBigIntDigitsLimit(digitsLimit: Int): JsoniterConfig = copy(bigIntDigitsLimit = digitsLimit)
  def withScalaTransientSupport: JsoniterConfig = copy(scalaTransientSupport = true)
  def withTransientNull: JsoniterConfig = copy(transientNull = true)

  /** Whether an empty JSON array/object (`[]`/`{}`) for a collection/map field with a default value decodes as that
    * default (`true`, the default, as in jsoniter-scala) or as an empty collection/map (`false`).
    */
  def withEmptyCollectionsAsDefault(asDefault: Boolean): JsoniterConfig = copy(emptyCollectionsAsDefault = asDefault)

  /** An empty JSON array/object (`[]`/`{}`) for a collection/map field with a default value decodes as an empty
    * collection/map, not as the default (a Kindlings superset of jsoniter-scala). Recommended with Kindlings'
    * write-everything defaults (`transientDefault`/`transientEmpty` off), under which a value with an empty collection
    * is written as `[]` and would otherwise be read back as the field's default.
    *
    * Deprecated in favour of jsoniter-scala's own option, `withUseDefaultForNullOrEmpty(false)`, which also decodes
    * `[]`/`{}` as an empty collection/map. Unlike this method it also decodes JSON `null` of `Option` and collection
    * fields as `None`/empty instead of the default.
    */
  @deprecated(
    "Use withUseDefaultForNullOrEmpty(false), jsoniter-scala's own option (it also decodes null as None/empty instead of the default)",
    "0.4.3"
  )
  def withEmptyCollectionsAsEmpty: JsoniterConfig = copy(emptyCollectionsAsDefault = false)

  // The options added in jsoniter-scala 2.43-2.45 are not constructor parameters: adding one would change the binary
  // signatures (`apply`, `copy`, `unapply`) that code compiled against earlier 0.4.x versions links to. One bit each in
  // `configFlags`, see `JsoniterConfig.DefaultFlags`.
  private var configFlags: Int = JsoniterConfig.DefaultFlags

  private def flag(bit: Int): Boolean = (configFlags & bit) != 0
  private def withFlag(bit: Int, value: Boolean): JsoniterConfig = {
    val updated = copy()
    updated.configFlags = if (value) configFlags | bit else configFlags & ~bit
    updated
  }

  /** As jsoniter-scala's `useDefaultForNullOrEmpty` (`true` by default): a JSON `null` of an `Option` field, and a JSON
    * `null` or an empty JSON array/object of a collection/map field, decode as the field's default value. When `false`,
    * default values of `Option` and collection fields are used for missing fields only (`null` is `None`, `[]` an empty
    * collection).
    */
  def useDefaultForNullOrEmpty: Boolean = flag(JsoniterConfig.UseDefaultForNullOrEmptyFlag)

  /** As jsoniter-scala's `allowNullForCollections` (`true` by default): a JSON `null` decodes as an empty collection,
    * array or map (or, with [[useDefaultForNullOrEmpty]], as the default value of a collection field). When `false`, it
    * is rejected (`expected '['` / `expected '{'`).
    */
  def allowNullForCollections: Boolean = flag(JsoniterConfig.AllowNullForCollectionsFlag)

  /** As jsoniter-scala's `allowStringifiedNumbers` (`false` by default): numbers are read from both JSON numbers and
    * JSON strings (`1` and `"1"`), and written as before.
    */
  def allowStringifiedNumbers: Boolean = flag(JsoniterConfig.AllowStringifiedNumbersFlag)

  /** As jsoniter-scala's `allowDecimalNotationForIntegers` (`false` by default): `Byte`, `Short`, `Int`, `Long` and
    * `BigInt` values are also read from JSON numbers with fractions or exponents (`1.0`, `1e0`) when they are whole
    * numbers in the range of the type.
    */
  def allowDecimalNotationForIntegers: Boolean = flag(JsoniterConfig.AllowDecimalNotationForIntegersFlag)

  /** As jsoniter-scala's `distinguishNullAndMissingNestedOptions` (`true` by default): with [[skipNestedOptionValues]],
    * a JSON `null` of an `Option[Option[_]]` decodes as `Some(None)` and a missing field as `None`. When `false`, both
    * decode as `None`.
    */
  def distinguishNullAndMissingNestedOptions: Boolean = flag(JsoniterConfig.DistinguishNullAndMissingNestedOptionsFlag)

  /** As jsoniter-scala's `deriveNestedClasses` (`true` by default): codecs of nested classes, objects, sealed types,
    * enums and value classes are derived. When `false`, they need implicit codecs (as circe's semi-automatic
    * derivation), except for the derived type itself (and its recursive references), the cases of a derived sealed
    * type, `Option`s, tuples and named tuples. Honoured when the config is known at compile time (a runtime config
    * cannot change which codecs are derived).
    */
  def deriveNestedClasses: Boolean = flag(JsoniterConfig.DeriveNestedClassesFlag)

  /** jsoniter-scala's `withUseDefaultForNullOrEmpty`, see [[useDefaultForNullOrEmpty]]. `false` covers what
    * [[withEmptyCollectionsAsEmpty]] does (for `[]`/`{}`), and also JSON `null` of `Option` and collection fields.
    */
  def withUseDefaultForNullOrEmpty(useDefault: Boolean): JsoniterConfig =
    withFlag(JsoniterConfig.UseDefaultForNullOrEmptyFlag, useDefault)

  /** jsoniter-scala's `withAllowNullForCollections`, see [[allowNullForCollections]]. */
  def withAllowNullForCollections(allowNull: Boolean): JsoniterConfig =
    withFlag(JsoniterConfig.AllowNullForCollectionsFlag, allowNull)

  /** jsoniter-scala's `withAllowStringifiedNumbers(true)`, see [[allowStringifiedNumbers]]. */
  def withAllowStringifiedNumbers: JsoniterConfig = withFlag(JsoniterConfig.AllowStringifiedNumbersFlag, true)

  /** jsoniter-scala's `withAllowDecimalNotationForIntegers(true)`, see [[allowDecimalNotationForIntegers]]. */
  def withAllowDecimalNotationForIntegers: JsoniterConfig =
    withFlag(JsoniterConfig.AllowDecimalNotationForIntegersFlag, true)

  /** jsoniter-scala's `withDistinguishNullAndMissingNestedOptions`, see [[distinguishNullAndMissingNestedOptions]]. */
  def withDistinguishNullAndMissingNestedOptions(distinguish: Boolean): JsoniterConfig =
    withFlag(JsoniterConfig.DistinguishNullAndMissingNestedOptionsFlag, distinguish)

  /** jsoniter-scala's `withDeriveNestedClasses`, see [[deriveNestedClasses]]. */
  def withDeriveNestedClasses(derive: Boolean): JsoniterConfig =
    withFlag(JsoniterConfig.DeriveNestedClassesFlag, derive)

  // Written out by hand (it is what the compiler would synthesize, plus `configFlags`): Scala 2 does not synthesize a
  // case class `copy` when the class declares one.
  def copy(
      fieldNameMapper: String => String = this.fieldNameMapper,
      adtLeafClassNameMapper: String => String = this.adtLeafClassNameMapper,
      discriminatorFieldName: Option[String] = this.discriminatorFieldName,
      skipUnexpectedFields: Boolean = this.skipUnexpectedFields,
      enumAsStrings: Boolean = this.enumAsStrings,
      mapAsArray: Boolean = this.mapAsArray,
      isStringified: Boolean = this.isStringified,
      decodingOnly: Boolean = this.decodingOnly,
      encodingOnly: Boolean = this.encodingOnly,
      circeLikeObjectEncoding: Boolean = this.circeLikeObjectEncoding,
      useScalaEnumValueId: Boolean = this.useScalaEnumValueId,
      transientDefault: Boolean = this.transientDefault,
      transientEmpty: Boolean = this.transientEmpty,
      transientNone: Boolean = this.transientNone,
      requireCollectionFields: Boolean = this.requireCollectionFields,
      requireDefaultFields: Boolean = this.requireDefaultFields,
      checkFieldDuplication: Boolean = this.checkFieldDuplication,
      bigDecimalPrecision: Int = this.bigDecimalPrecision,
      bigDecimalScaleLimit: Int = this.bigDecimalScaleLimit,
      bigDecimalDigitsLimit: Int = this.bigDecimalDigitsLimit,
      mapMaxInsertNumber: Int = this.mapMaxInsertNumber,
      setMaxInsertNumber: Int = this.setMaxInsertNumber,
      bitSetValueLimit: Int = this.bitSetValueLimit,
      javaEnumValueNameMapper: String => String = this.javaEnumValueNameMapper,
      skipNestedOptionValues: Boolean = this.skipNestedOptionValues,
      alwaysEmitDiscriminator: Boolean = this.alwaysEmitDiscriminator,
      inlineOneValueClasses: Boolean = this.inlineOneValueClasses,
      requireDiscriminatorFirst: Boolean = this.requireDiscriminatorFirst,
      bigIntDigitsLimit: Int = this.bigIntDigitsLimit,
      scalaTransientSupport: Boolean = this.scalaTransientSupport,
      transientNull: Boolean = this.transientNull,
      emptyCollectionsAsDefault: Boolean = this.emptyCollectionsAsDefault
  ): JsoniterConfig = {
    val updated = new JsoniterConfig(
      fieldNameMapper,
      adtLeafClassNameMapper,
      discriminatorFieldName,
      skipUnexpectedFields,
      enumAsStrings,
      mapAsArray,
      isStringified,
      decodingOnly,
      encodingOnly,
      circeLikeObjectEncoding,
      useScalaEnumValueId,
      transientDefault,
      transientEmpty,
      transientNone,
      requireCollectionFields,
      requireDefaultFields,
      checkFieldDuplication,
      bigDecimalPrecision,
      bigDecimalScaleLimit,
      bigDecimalDigitsLimit,
      mapMaxInsertNumber,
      setMaxInsertNumber,
      bitSetValueLimit,
      javaEnumValueNameMapper,
      skipNestedOptionValues,
      alwaysEmitDiscriminator,
      inlineOneValueClasses,
      requireDiscriminatorFirst,
      bigIntDigitsLimit,
      scalaTransientSupport,
      transientNull,
      emptyCollectionsAsDefault
    )
    updated.configFlags = configFlags
    updated
  }

  override def equals(other: Any): Boolean = other match {
    case that: JsoniterConfig =>
      productArity == that.productArity && productIterator.sameElements(that.productIterator) &&
      configFlags == that.configFlags
    case _ => false
  }
  override def hashCode: Int = scala.runtime.ScalaRunTime._hashCode(this) * 31 + configFlags
  override def toString: String = {
    val fields = scala.runtime.ScalaRunTime._toString(this)
    val extras = List(
      "useDefaultForNullOrEmpty" -> (useDefaultForNullOrEmpty, true),
      "allowNullForCollections" -> (allowNullForCollections, true),
      "allowStringifiedNumbers" -> (allowStringifiedNumbers, false),
      "allowDecimalNotationForIntegers" -> (allowDecimalNotationForIntegers, false),
      "distinguishNullAndMissingNestedOptions" -> (distinguishNullAndMissingNestedOptions, true),
      "deriveNestedClasses" -> (deriveNestedClasses, true)
    ).collect { case (name, (value, default)) if value != default => s"$name=$value" }
    if (extras.isEmpty) fields else s"${fields.dropRight(1)},${extras.mkString(",")})"
  }
}
object JsoniterConfig {

  private val UseDefaultForNullOrEmptyFlag = 1
  private val AllowNullForCollectionsFlag = 2
  private val AllowStringifiedNumbersFlag = 4
  private val AllowDecimalNotationForIntegersFlag = 8
  private val DistinguishNullAndMissingNestedOptionsFlag = 16
  private val DeriveNestedClassesFlag = 32
  // jsoniter-scala's defaults: `true` for useDefaultForNullOrEmpty, allowNullForCollections,
  // distinguishNullAndMissingNestedOptions and deriveNestedClasses.
  private val DefaultFlags =
    UseDefaultForNullOrEmptyFlag | AllowNullForCollectionsFlag | DistinguishNullAndMissingNestedOptionsFlag |
      DeriveNestedClassesFlag

  implicit val default: JsoniterConfig = JsoniterConfig()

  /** jsoniter-scala's error for contradictory settings, if any. Checked at compile time for configs known then, and
    * otherwise when a codec is created (`IllegalArgumentException`).
    */
  def configError(config: JsoniterConfig): Option[String] =
    if (config.decodingOnly && config.encodingOnly)
      Some("'decodingOnly' and 'encodingOnly' cannot be 'true' simultaneously")
    else if (config.requireCollectionFields && config.transientEmpty)
      Some("'requireCollectionFields' and 'transientEmpty' cannot be 'true' simultaneously")
    else if (config.requireDefaultFields && config.transientDefault)
      Some("'requireDefaultFields' and 'transientDefault' cannot be 'true' simultaneously")
    else if (config.circeLikeObjectEncoding && config.discriminatorFieldName.isDefined)
      Some("'discriminatorFieldName' should be 'None' when 'circeLikeObjectEncoding' is 'true'")
    else if (config.alwaysEmitDiscriminator && config.discriminatorFieldName.isEmpty)
      Some("'discriminatorFieldName' should not be 'None' when 'alwaysEmitDiscriminator' is 'true'")
    else None

  /** Throws `IllegalArgumentException` for a contradictory config (see [[configError]]). */
  def validate(config: JsoniterConfig): Unit =
    configError(config).foreach(msg => throw new IllegalArgumentException(msg))

  /** A name mapper applied as jsoniter-scala applies them (`mapper.lift(name).getOrElse(name)`): a `PartialFunction`
    * keeps the names it is not defined at.
    */
  def totalize(f: String => String): String => String = f match {
    case pf: PartialFunction[String, String] @unchecked => s => pf.applyOrElse(s, identity[String])
    case total                                          => total
  }

  val jsoniterScalaDefaults: JsoniterConfig = JsoniterConfig(
    discriminatorFieldName = Some("type"),
    transientDefault = true,
    transientEmpty = true,
    transientNone = true,
    checkFieldDuplication = true,
    mapMaxInsertNumber = 1024,
    setMaxInsertNumber = 1024
  )

  // Presets equivalent to jsoniter-scala's `JsonCodecMaker.makeXxx` entry points: `KindlingsJsonValueCodec.derived[A]`
  // with one of them is upstream's `JsonCodecMaker.makeXxx[A]` (built on [[jsoniterScalaDefaults]], i.e. upstream's
  // `CodecMakerConfig` defaults, with exactly the settings each `makeXxx` changes).

  /** `JsonCodecMaker.makeWithoutDiscriminator` */
  lazy val makeWithoutDiscriminator: JsoniterConfig = jsoniterScalaDefaults.copy(discriminatorFieldName = None)

  /** `JsonCodecMaker.makeWithRequiredCollectionFields` */
  lazy val makeWithRequiredCollectionFields: JsoniterConfig =
    jsoniterScalaDefaults.copy(transientEmpty = false, requireCollectionFields = true)

  /** `JsonCodecMaker.makeWithRequiredCollectionFieldsAndNameAsDiscriminatorFieldName` */
  lazy val makeWithRequiredCollectionFieldsAndNameAsDiscriminatorFieldName: JsoniterConfig =
    makeWithRequiredCollectionFields.copy(discriminatorFieldName = Some("name"))

  /** `JsonCodecMaker.makeWithRequiredDefaultFields` */
  lazy val makeWithRequiredDefaultFields: JsoniterConfig =
    jsoniterScalaDefaults.copy(transientDefault = false, requireDefaultFields = true)

  /** `JsonCodecMaker.makeWithSkipNestedOptionValues` */
  lazy val makeWithSkipNestedOptionValues: JsoniterConfig = jsoniterScalaDefaults.copy(skipNestedOptionValues = true)

  /** `JsonCodecMaker.makeCirceLike` */
  lazy val makeCirceLike: JsoniterConfig = jsoniterScalaDefaults
    .copy(
      transientEmpty = false,
      transientDefault = false,
      transientNone = false,
      discriminatorFieldName = None,
      circeLikeObjectEncoding = true,
      requireCollectionFields = true,
      requireDefaultFields = true,
      checkFieldDuplication = false,
      skipNestedOptionValues = true
    )
    .withAllowNullForCollections(false)
    .withUseDefaultForNullOrEmpty(false)
    .withAllowStringifiedNumbers
    .withAllowDecimalNotationForIntegers
    .withDistinguishNullAndMissingNestedOptions(false)

  /** `JsonCodecMaker.makeCirceLikeSnakeCased` */
  lazy val makeCirceLikeSnakeCased: JsoniterConfig = makeCirceLike.copy(
    adtLeafClassNameMapper = simpleClassName.andThen(enforce_snake_case),
    fieldNameMapper = enforce_snake_case,
    javaEnumValueNameMapper = enforce_snake_case
  )

  /** `JsonCodecMaker.makeOpenapiLike` (recursive types are always allowed in Kindlings) */
  lazy val makeOpenapiLike: JsoniterConfig =
    jsoniterScalaDefaults.copy(transientEmpty = false, transientDefault = false, requireCollectionFields = true)

  /** `JsonCodecMaker.makeOpenapiLike(discriminatorFieldName)` */
  def makeOpenapiLike(discriminatorFieldName: String): JsoniterConfig =
    makeOpenapiLike.copy(requireDiscriminatorFirst = false, discriminatorFieldName = Some(discriminatorFieldName))

  /** `JsonCodecMaker.makeOpenapiLike(discriminatorFieldName, adtLeafClassNameMapper)`: the mapper receives simple class
    * names.
    */
  def makeOpenapiLike(
      discriminatorFieldName: String,
      adtLeafClassNameMapper: PartialFunction[String, String]
  ): JsoniterConfig =
    makeOpenapiLike(discriminatorFieldName).copy(adtLeafClassNameMapper =
      simpleClassName.andThen(adtLeafClassNameMapper)
    )

  /** `JsonCodecMaker.makeOpenapiLikeWithoutDiscriminator` */
  lazy val makeOpenapiLikeWithoutDiscriminator: JsoniterConfig = makeOpenapiLike.copy(discriminatorFieldName = None)

  /** The simple name of a fully-qualified class name (the default `adtLeafClassNameMapper`), as jsoniter-scala's
    * `JsonCodecMaker.simpleClassName`.
    */
  lazy val simpleClassName: String => String = { fullClassName =>
    val lastComponent = fullClassName.substring(Math.max(fullClassName.lastIndexOf('.') + 1, 0))
    var localPrefixIndex = 0
    while (lastComponent.startsWith("_$", localPrefixIndex)) localPrefixIndex += 2
    lastComponent.substring(localPrefixIndex)
  }

  /** jsoniter-scala's `JsonCodecMaker.enforceCamelCase`: `snake_case`/`kebab-case`/`PascalCase` to `camelCase`. */
  lazy val enforceCamelCase: String => String = s => enforceCamelOrPascalCase(s, toPascal = false)

  /** jsoniter-scala's `JsonCodecMaker.EnforcePascalCase`. */
  lazy val EnforcePascalCase: String => String = s => enforceCamelOrPascalCase(s, toPascal = true)

  /** jsoniter-scala's `JsonCodecMaker.enforce_snake_case`: `"HTTPServer"` is `"http_server"`, `"field1"` is `"field_1"`
    * (non-alphabetic characters are separated).
    */
  lazy val enforce_snake_case: String => String = s => enforceSnakeOrKebabCaseWithSeparatedNonAlphabetic(s, '_')

  /** jsoniter-scala's `JsonCodecMaker.enforce_snake_case2`: as [[enforce_snake_case]], but `"field1"` is `"field1"`. */
  lazy val enforce_snake_case2: String => String = s => enforceSnakeOrKebabCaseWithJoinedNonAlphabetic(s, '_')

  /** jsoniter-scala's ``JsonCodecMaker.`enforce-kebab-case` ``. */
  lazy val `enforce-kebab-case`: String => String = s => enforceSnakeOrKebabCaseWithSeparatedNonAlphabetic(s, '-')

  /** jsoniter-scala's ``JsonCodecMaker.`enforce-kebab-case2` ``. */
  lazy val `enforce-kebab-case2`: String => String = s => enforceSnakeOrKebabCaseWithJoinedNonAlphabetic(s, '-')

  /** `SCREAMING_SNAKE_CASE`: [[enforce_snake_case]] upper-cased. */
  lazy val screamingSnakeCase: String => String = s => enforce_snake_case(s).toUpperCase

  private def enforceCamelOrPascalCase(s: String, toPascal: Boolean): String = {
    import java.lang.Character.{isLowerCase, isUpperCase, toLowerCase, toUpperCase}
    val len = s.length
    val sb = new java.lang.StringBuilder(len)
    if (s.indexOf('_') < 0 && s.indexOf('-') < 0) {
      if (len > 0) {
        val firstChar = s.charAt(0)
        sb.append(if (toPascal) toUpperCase(firstChar) else toLowerCase(firstChar))
        var i = 0
        while (i < len && isUpperCase(s.charAt(i))) i += 1
        if (i > 1 && i < len && isLowerCase(s.charAt(i))) i -= 1
        val limit = Math.max(i, 1)
        i = 1
        while (i < limit) {
          sb.append(toLowerCase(s.charAt(i)))
          i += 1
        }
        while (i < len) {
          sb.append(s.charAt(i))
          i += 1
        }
      }
    } else {
      var i = 0
      var isPrecedingDash = toPascal
      while (i < len) isPrecedingDash = {
        val ch = s.charAt(i)
        i += 1
        (ch == '_' || ch == '-') || {
          sb.append(if (isPrecedingDash) toUpperCase(ch) else toLowerCase(ch))
          false
        }
      }
    }
    sb.toString
  }

  private def enforceSnakeOrKebabCaseWithSeparatedNonAlphabetic(s: String, separator: Char): String = {
    import java.lang.Character.{isLowerCase, toLowerCase}
    val len = s.length
    val sb = new java.lang.StringBuilder(len << 1)
    var i = 0
    var isPrecedingLowerCased = false
    while (i < len) isPrecedingLowerCased = {
      val ch = s.charAt(i)
      i += 1
      if (ch == '_' || ch == '-') {
        sb.append(separator)
        false
      } else if (isLowerCase(ch)) {
        sb.append(ch)
        true
      } else {
        if (isPrecedingLowerCased || i > 1 && i < len && isLowerCase(s.charAt(i))) { val _ = sb.append(separator) }
        sb.append(toLowerCase(ch))
        false
      }
    }
    sb.toString
  }

  private def enforceSnakeOrKebabCaseWithJoinedNonAlphabetic(s: String, separator: Char): String = {
    import java.lang.Character.{isAlphabetic, isLowerCase, isUpperCase, toLowerCase}
    val len = s.length
    val sb = new java.lang.StringBuilder(len << 1)
    var i = 0
    var isPrecedingNotUpperCased = false
    while (i < len) isPrecedingNotUpperCased = {
      val ch = s.charAt(i)
      i += 1
      if (ch == '_' || ch == '-') {
        if (i > 1 && i < len && !isAlphabetic(s.charAt(i).toInt)) isPrecedingNotUpperCased
        else {
          sb.append(separator)
          false
        }
      } else if (!isUpperCase(ch)) {
        sb.append(ch)
        true
      } else {
        if (isPrecedingNotUpperCased || i > 1 && i < len && isLowerCase(s.charAt(i))) { val _ = sb.append(separator) }
        sb.append(toLowerCase(ch))
        false
      }
    }
    sb.toString
  }
}
