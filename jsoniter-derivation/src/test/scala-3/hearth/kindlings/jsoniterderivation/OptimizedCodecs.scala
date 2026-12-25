package hearth.kindlings.jsoniterderivation

import scala.annotation.nowarn

/** Codecs derived with an explicit, compile-time-evaluable config, so they use the OPTIMIZED codegen
  * (`DecoderCtx.evaluatedConfig` is defined). Their runtime-config counterparts use the `@volatile var`s in
  * `ParityRuntimeConfigs` / `AbsentFieldsRuntimeConfigs`. Kept in sync with the Scala 2.13 version of this file: the
  * only difference is the syntax of passing the config explicitly.
  */
object OptimizedCodecs {
  val strictPrimitive: KindlingsJsonValueCodec[AbsentPrimitive] =
    KindlingsJsonValueCodec.derived[AbsentPrimitive](using JsoniterConfig.default.withSkipUnexpectedFields(false))
  val absentAllTransient: KindlingsJsonValueCodec[AbsentFieldsRecord] =
    KindlingsJsonValueCodec.derived[AbsentFieldsRecord](using
      JsoniterConfig.default.withTransientNone.withTransientDefault.withTransientEmpty
    )
  val absentRequireDefault: KindlingsJsonValueCodec[AbsentFieldsRecord] =
    KindlingsJsonValueCodec.derived[AbsentFieldsRecord](using JsoniterConfig.default.withRequireDefaultFields)
  val absentRequireDefaultOptionNone: KindlingsJsonValueCodec[AbsentOptionWithNoneDefault] =
    KindlingsJsonValueCodec.derived[AbsentOptionWithNoneDefault](using JsoniterConfig.default.withRequireDefaultFields)
  val absentRequireCollection: KindlingsJsonValueCodec[AbsentFieldsRecord] =
    KindlingsJsonValueCodec.derived[AbsentFieldsRecord](using JsoniterConfig.default.withRequireCollectionFields)
  val absentStrict: KindlingsJsonValueCodec[AbsentFieldsRecord] =
    KindlingsJsonValueCodec.derived[AbsentFieldsRecord](using JsoniterConfig.default.withSkipUnexpectedFields(false))
  val absentCheckDuplication: KindlingsJsonValueCodec[AbsentFieldsRecord] =
    KindlingsJsonValueCodec.derived[AbsentFieldsRecord](using JsoniterConfig.default.withCheckFieldDuplication)
  val absentDiscriminator: KindlingsJsonValueCodec[AbsentAdt] =
    KindlingsJsonValueCodec.derived[AbsentAdt](using JsoniterConfig.default.withDiscriminator("type"))
  val absentSnakeCase: KindlingsJsonValueCodec[AbsentCamelCase] =
    KindlingsJsonValueCodec.derived[AbsentCamelCase](using JsoniterConfig.default.withSnakeCaseFieldNames)
  val strictTwelve: KindlingsJsonValueCodec[TwelveFields] =
    KindlingsJsonValueCodec.derived[TwelveFields](using
      JsoniterConfig.default.withSkipUnexpectedFields(false).withCheckFieldDuplication
    )
  val strictZero: KindlingsJsonValueCodec[ParityZeroFields] =
    KindlingsJsonValueCodec.derived[ParityZeroFields](using JsoniterConfig.default.withSkipUnexpectedFields(false))
  val strictAllTransient: KindlingsJsonValueCodec[ParityAllTransient] =
    KindlingsJsonValueCodec.derived[ParityAllTransient](using JsoniterConfig.default.withSkipUnexpectedFields(false))
  val setLimit10List: KindlingsJsonValueCodec[List[Int]] =
    KindlingsJsonValueCodec.derived[List[Int]](using JsoniterConfig.default.withSetMaxInsertNumber(10))
  val setLimit10Set: KindlingsJsonValueCodec[Set[Int]] =
    KindlingsJsonValueCodec.derived[Set[Int]](using JsoniterConfig.default.withSetMaxInsertNumber(10))
  val jsoniterScalaDefaultsList: KindlingsJsonValueCodec[List[Int]] =
    KindlingsJsonValueCodec.derived[List[Int]](using JsoniterConfig.jsoniterScalaDefaults)
  val jsoniterScalaDefaultsSet: KindlingsJsonValueCodec[Set[Int]] =
    KindlingsJsonValueCodec.derived[Set[Int]](using JsoniterConfig.jsoniterScalaDefaults)
  val transientEmpty: KindlingsJsonValueCodec[ParityEmptyCapable] =
    KindlingsJsonValueCodec.derived[ParityEmptyCapable](using JsoniterConfig.default.withTransientEmpty)
  val transientDefault: KindlingsJsonValueCodec[ParityArrayDefault] =
    KindlingsJsonValueCodec.derived[ParityArrayDefault](using JsoniterConfig.default.withTransientDefault)
  val requireCollectionNulls: KindlingsJsonValueCodec[ParityNullCollections] =
    KindlingsJsonValueCodec.derived[ParityNullCollections](using JsoniterConfig.default.withRequireCollectionFields)
  val precision5: KindlingsJsonValueCodec[ParityBigDecimal] =
    KindlingsJsonValueCodec.derived[ParityBigDecimal](using JsoniterConfig.default.withBigDecimalPrecision(5))
  val scaleLimit2: KindlingsJsonValueCodec[ParityBigDecimal] =
    KindlingsJsonValueCodec.derived[ParityBigDecimal](using JsoniterConfig.default.withBigDecimalScaleLimit(2))
  val digitsLimit3: KindlingsJsonValueCodec[ParityBigDecimal] =
    KindlingsJsonValueCodec.derived[ParityBigDecimal](using JsoniterConfig.default.withBigDecimalDigitsLimit(3))
  val bigIntDigitsLimit3: KindlingsJsonValueCodec[ParityBigInt] =
    KindlingsJsonValueCodec.derived[ParityBigInt](using JsoniterConfig.default.withBigIntDigitsLimit(3))
  val alwaysEmitLeaf: KindlingsJsonValueCodec[ParityAAA] = KindlingsJsonValueCodec.derived[ParityAAA](using
    JsoniterConfig.default.withDiscriminator("type").withAlwaysEmitDiscriminator
  )
  val alwaysEmitObject: KindlingsJsonValueCodec[ParityDDD.type] = KindlingsJsonValueCodec.derived[ParityDDD.type](using
    JsoniterConfig.default.withDiscriminator("type").withAlwaysEmitDiscriminator
  )
  val alwaysEmitBase: KindlingsJsonValueCodec[ParityAdt] = KindlingsJsonValueCodec.derived[ParityAdt](using
    JsoniterConfig.default.withDiscriminator("type").withAlwaysEmitDiscriminator
  )
  val alwaysEmitStrictLeaf: KindlingsJsonValueCodec[ParityAAA] = KindlingsJsonValueCodec.derived[ParityAAA](using
    JsoniterConfig.default.withDiscriminator("type").withAlwaysEmitDiscriminator.withSkipUnexpectedFields(false)
  )
  val alwaysEmitCheckDuplicationLeaf: KindlingsJsonValueCodec[ParityAAA] =
    KindlingsJsonValueCodec.derived[ParityAAA](using
      JsoniterConfig.default.withDiscriminator("type").withAlwaysEmitDiscriminator.withCheckFieldDuplication
    )
  val skipNestedOptions: KindlingsJsonValueCodec[List[ParityNestedOptions]] =
    KindlingsJsonValueCodec.derived[List[ParityNestedOptions]](using
      JsoniterConfig.default.withTransientNone.withSkipNestedOptionValues
    )
  val discriminatorZeroAdt: KindlingsJsonValueCodec[ParityZeroAdt] =
    KindlingsJsonValueCodec.derived[ParityZeroAdt](using JsoniterConfig.default.withDiscriminator("type"))
  val discriminatorStrictZeroAdt: KindlingsJsonValueCodec[ParityZeroAdt] =
    KindlingsJsonValueCodec.derived[ParityZeroAdt](using
      JsoniterConfig.default.withDiscriminator("type").withSkipUnexpectedFields(false)
    )
  val discriminatorCheckDuplication: KindlingsJsonValueCodec[ParityAdt] =
    KindlingsJsonValueCodec.derived[ParityAdt](using
      JsoniterConfig.default.withDiscriminator("type").withCheckFieldDuplication
    )
  val defaultsAdt: KindlingsJsonValueCodec[ParityDefaultsAdt] =
    KindlingsJsonValueCodec.derived[ParityDefaultsAdt](using JsoniterConfig.default.withDiscriminator("type"))
  val defaults2RequireDefaults: KindlingsJsonValueCodec[ParityDefaults2] =
    KindlingsJsonValueCodec.derived[ParityDefaults2](using JsoniterConfig.default.withRequireDefaultFields)
  val inlineOneValueClasses: KindlingsJsonValueCodec[ParityHasWrapper] =
    KindlingsJsonValueCodec.derived[ParityHasWrapper](using JsoniterConfig.default.withInlineOneValueClasses)
  val mapAsArray: KindlingsJsonValueCodec[Map[String, Int]] =
    KindlingsJsonValueCodec.derived[Map[String, Int]](using JsoniterConfig.default.withMapAsArray)
  val mapAsArrayIntKeys: KindlingsJsonValueCodec[Map[Int, String]] =
    KindlingsJsonValueCodec.derived[Map[Int, String]](using JsoniterConfig.default.withMapAsArray)
  val discAnywhere: KindlingsJsonValueCodec[List[DiscAdt]] = KindlingsJsonValueCodec.derived[List[DiscAdt]](using
    JsoniterConfig.default.withDiscriminator("type").withRequireDiscriminatorFirst(false)
  )
  val discAnywhereT: KindlingsJsonValueCodec[List[DiscAdt]] = KindlingsJsonValueCodec.derived[List[DiscAdt]](using
    JsoniterConfig.default.withDiscriminator("t").withRequireDiscriminatorFirst(false)
  )
  val discAnywhereStrict: KindlingsJsonValueCodec[List[DiscAdt]] = KindlingsJsonValueCodec.derived[List[DiscAdt]](using
    JsoniterConfig.default
      .withDiscriminator("type")
      .withRequireDiscriminatorFirst(false)
      .withSkipUnexpectedFields(false)
  )
  val discAnywhereCheckDuplication: KindlingsJsonValueCodec[List[DiscAdt]] =
    KindlingsJsonValueCodec.derived[List[DiscAdt]](using
      JsoniterConfig.default.withDiscriminator("type").withRequireDiscriminatorFirst(false).withCheckFieldDuplication
    )
  val discFirst: KindlingsJsonValueCodec[List[DiscAdt]] =
    KindlingsJsonValueCodec.derived[List[DiscAdt]](using JsoniterConfig.default.withDiscriminator("type"))
  val adtCirceLike: KindlingsJsonValueCodec[List[ParityAdt]] =
    KindlingsJsonValueCodec.derived[List[ParityAdt]](using JsoniterConfig.default.withCirceLikeObjectEncoding)
  val adtDiscriminator: KindlingsJsonValueCodec[List[ParityAdt]] =
    KindlingsJsonValueCodec.derived[List[ParityAdt]](using JsoniterConfig.default.withDiscriminator("type"))
  val directionsDiscriminator: KindlingsJsonValueCodec[List[CardinalDirection]] =
    KindlingsJsonValueCodec.derived[List[CardinalDirection]](using JsoniterConfig.default.withDiscriminator("type"))
  val directionsEnumAsStrings: KindlingsJsonValueCodec[List[CardinalDirection]] =
    KindlingsJsonValueCodec.derived[List[CardinalDirection]](using
      JsoniterConfig.default.withDiscriminator("type").withEnumAsStrings
    )
  val enumsDiscriminator: KindlingsJsonValueCodec[ParityEnums] =
    KindlingsJsonValueCodec.derived[ParityEnums](using JsoniterConfig.default.withDiscriminator("type"))
  val enumIds: KindlingsJsonValueCodec[ParityEnums] = KindlingsJsonValueCodec.derived[ParityEnums](using
    JsoniterConfig.default.withDiscriminator("type").withUseScalaEnumValueId
  )
  val stringifiedAll: KindlingsJsonValueCodec[ParityAllNumbers] =
    KindlingsJsonValueCodec.derived[ParityAllNumbers](using JsoniterConfig.default.withStringified)
  val stringifiedInt: KindlingsJsonValueCodec[Int] =
    KindlingsJsonValueCodec.derived[Int](using JsoniterConfig.default.withStringified)
  val stringifiedSet: KindlingsJsonValueCodec[scala.collection.mutable.Set[List[BigDecimal]]] = KindlingsJsonValueCodec
    .derived[scala.collection.mutable.Set[List[BigDecimal]]](using JsoniterConfig.default.withStringified)
  val stringifiedOption: KindlingsJsonValueCodec[Option[BigInt]] =
    KindlingsJsonValueCodec.derived[Option[BigInt]](using JsoniterConfig.default.withStringified)
  val stringifiedDigits3: KindlingsJsonValueCodec[List[BigDecimal]] =
    KindlingsJsonValueCodec.derived[List[BigDecimal]](using
      JsoniterConfig.default.withStringified.withBigDecimalDigitsLimit(3)
    )
  val stringifiedIds: KindlingsJsonValueCodec[ParityLocation.ParityLocation] =
    KindlingsJsonValueCodec.derived[ParityLocation.ParityLocation](using
      JsoniterConfig.default.withStringified.withUseScalaEnumValueId
    )
  val transientNull: KindlingsJsonValueCodec[ParityNullable] =
    KindlingsJsonValueCodec.derived[ParityNullable](using JsoniterConfig.default.withTransientNull)
  val scalaTransient: KindlingsJsonValueCodec[ParityScalaTransient] =
    KindlingsJsonValueCodec.derived[ParityScalaTransient](using JsoniterConfig.default.withScalaTransientSupport)
  val bigDecimalDigitsLimit3BigInt: KindlingsJsonValueCodec[ParityBigInt] =
    KindlingsJsonValueCodec.derived[ParityBigInt](using JsoniterConfig.default.withBigDecimalDigitsLimit(3))
  val stringifiedLiteral: KindlingsJsonValueCodec[2] =
    KindlingsJsonValueCodec.derived[2](using JsoniterConfig.default.withStringified)
  val nonCaseDefaults: KindlingsJsonValueCodec[ParityNonCaseWithDefaults] =
    KindlingsJsonValueCodec.derived[ParityNonCaseWithDefaults](using JsoniterConfig.jsoniterScalaDefaults)
  val plainAdtDiscriminator: KindlingsJsonValueCodec[List[ParityPlainAdt]] =
    KindlingsJsonValueCodec.derived[List[ParityPlainAdt]](using JsoniterConfig.default.withDiscriminator("type"))
  val sealedBaseDiscriminator: KindlingsJsonValueCodec[List[ParitySealedBase]] =
    KindlingsJsonValueCodec.derived[List[ParitySealedBase]](using JsoniterConfig.default.withDiscriminator("type"))
  val multiListDefault: KindlingsJsonValueCodec[ParityMultiListDefault] =
    KindlingsJsonValueCodec.derived[ParityMultiListDefault](using JsoniterConfig.jsoniterScalaDefaults)
  val multiListDefaultRequired: KindlingsJsonValueCodec[ParityMultiListDefault] =
    KindlingsJsonValueCodec.derived[ParityMultiListDefault](using JsoniterConfig.default.withRequireDefaultFields)
  val multiListDependent: KindlingsJsonValueCodec[ParityMultiListDependent] =
    KindlingsJsonValueCodec.derived[ParityMultiListDependent](using JsoniterConfig.jsoniterScalaDefaults)
  val genericMultiList: KindlingsJsonValueCodec[ParityGenericMultiList[String]] =
    KindlingsJsonValueCodec.derived[ParityGenericMultiList[String]](using JsoniterConfig.jsoniterScalaDefaults)
  val multiListAdt: KindlingsJsonValueCodec[List[ParityMultiListAdt]] =
    KindlingsJsonValueCodec.derived[List[ParityMultiListAdt]](using JsoniterConfig.default.withDiscriminator("type"))
  val nestedOptions3: KindlingsJsonValueCodec[ParityNestedOptions3] =
    KindlingsJsonValueCodec.derived[ParityNestedOptions3](using JsoniterConfig.jsoniterScalaDefaults)
  val nestedOptions3CirceLike: KindlingsJsonValueCodec[ParityNestedOptions3] =
    KindlingsJsonValueCodec.derived[ParityNestedOptions3](using JsoniterConfig.default.withCirceLikeObjectEncoding)
  val nullableTransientNull: KindlingsJsonValueCodec[ParityNullableFields] =
    KindlingsJsonValueCodec.derived[ParityNullableFields](using JsoniterConfig.default.withTransientNull)
  val customLeafDiscriminator: KindlingsJsonValueCodec[List[ParityCustomAdt]] =
    KindlingsJsonValueCodec.derived[List[ParityCustomAdt]](using JsoniterConfig.default.withDiscriminator("type"))
  val customLeafDiscriminatorAnywhere: KindlingsJsonValueCodec[List[ParityCustomAdt]] =
    KindlingsJsonValueCodec.derived[List[ParityCustomAdt]](using
      JsoniterConfig.default.withDiscriminator("type").withRequireDiscriminatorFirst(false)
    )
  val iteratorField: KindlingsJsonValueCodec[ParityIteratorField] =
    KindlingsJsonValueCodec.derived[ParityIteratorField](using JsoniterConfig.jsoniterScalaDefaults)
  val inlineKeys: KindlingsJsonValueCodec[Map[ParityUserKey, Int]] =
    KindlingsJsonValueCodec.derived[Map[ParityUserKey, Int]](using JsoniterConfig.default.withInlineOneValueClasses)
  val inlineTagged: KindlingsJsonValueCodec[List[ParityTaggedId]] =
    KindlingsJsonValueCodec.derived[List[ParityTaggedId]](using JsoniterConfig.default.withInlineOneValueClasses)
  val emptyCollAsDefault: KindlingsJsonValueCodec[EmptyCollDefaults] =
    KindlingsJsonValueCodec.derived[EmptyCollDefaults](using JsoniterConfig.default)
  @nowarn("cat=deprecation")
  val emptyCollAsEmpty: KindlingsJsonValueCodec[EmptyCollDefaults] =
    KindlingsJsonValueCodec.derived[EmptyCollDefaults](using JsoniterConfig.default.withEmptyCollectionsAsEmpty)
  val circeLikePreset: KindlingsJsonValueCodec[List[ParityAdt]] =
    KindlingsJsonValueCodec.derived[List[ParityAdt]](using JsoniterConfig.makeCirceLike)
  val openapiPreset: KindlingsJsonValueCodec[ParityPresetRecord] =
    KindlingsJsonValueCodec.derived[ParityPresetRecord](using JsoniterConfig.makeOpenapiLike)
  val openapiPresetAdt: KindlingsJsonValueCodec[List[ParityAdt]] =
    KindlingsJsonValueCodec.derived[List[ParityAdt]](using
      JsoniterConfig.makeOpenapiLike("kind", OptimizedCodecsHelpers.aaaMapper)
    )
  // UpstreamOracleFindingsSpec
  val uofMapLimit0: KindlingsJsonValueCodec[Map[String, Int]] =
    KindlingsJsonValueCodec.derived[Map[String, Int]](using JsoniterConfig.default.withMapMaxInsertNumber(0))
  val uofMapLimit1: KindlingsJsonValueCodec[Map[String, Int]] =
    KindlingsJsonValueCodec.derived[Map[String, Int]](using JsoniterConfig.default.withMapMaxInsertNumber(1))
  val uofInlineNameMap: KindlingsJsonValueCodec[UofNameMap] =
    KindlingsJsonValueCodec.derived[UofNameMap](using JsoniterConfig.default.withInlineOneValueClasses)
  val uofEncodingOnly: KindlingsJsonValueCodec[UofPerson] =
    KindlingsJsonValueCodec.derived[UofPerson](using JsoniterConfig.default.withEncodingOnly)
  val uofShapeDiscriminator: KindlingsJsonValueCodec[UofShape] =
    KindlingsJsonValueCodec.derived[UofShape](using JsoniterConfig.default.withDiscriminator("type"))
  val uofShapeDiscriminatorAnywhere: KindlingsJsonValueCodec[UofShape] = KindlingsJsonValueCodec.derived[UofShape](using
    JsoniterConfig.default.withDiscriminator("type").withRequireDiscriminatorFirst(false)
  )
  val uofShapeCirceLike: KindlingsJsonValueCodec[UofShape] =
    KindlingsJsonValueCodec.derived[UofShape](using JsoniterConfig.default.withCirceLikeObjectEncoding)
  val uofScalaEnumValueId: KindlingsJsonValueCodec[UofLevelHolder] =
    KindlingsJsonValueCodec.derived[UofLevelHolder](using JsoniterConfig.default.withUseScalaEnumValueId)

  // JsoniterScalaSpecParitySpec
  val spsBodiesById: KindlingsJsonValueCodec[SpsBodies] =
    KindlingsJsonValueCodec.derived[SpsBodies](using JsoniterConfig.default.withUseScalaEnumValueId)
  val spsTemperaturesById: KindlingsJsonValueCodec[List[SpsTemperature.Value]] =
    KindlingsJsonValueCodec.derived[List[SpsTemperature.Value]](using JsoniterConfig.default.withUseScalaEnumValueId)
  val spsNameInlined: KindlingsJsonValueCodec[UofName] =
    KindlingsJsonValueCodec.derived[UofName](using JsoniterConfig.default.withInlineOneValueClasses)
  val spsDependentInlined: KindlingsJsonValueCodec[List[SpsDependent]] =
    KindlingsJsonValueCodec.derived[List[SpsDependent]](using JsoniterConfig.default.withInlineOneValueClasses)
  val spsZoneWithDiscriminator: KindlingsJsonValueCodec[SpsZone] =
    KindlingsJsonValueCodec.derived[SpsZone](using JsoniterConfig.default.withDiscriminator("zoneId"))
}
object OptimizedCodecsHelpers {
  // (a partial-function literal inside the config argument is duplicated by the Scala 2 macro expansion: keep it in a
  // val, see docs/user-guide/jsoniter-derivation.md)
  val aaaMapper: PartialFunction[String, String] = { case "ParityAAA" => "aaa"; case s => s }
}
