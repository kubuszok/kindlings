package hearth.kindlings.jsoniterderivation

import hearth.MacroSuite

/** Compile-time validations of jsoniter-scala (Spec ~2365, ~2731, ~2803, ~3195, ~3223), for compile-time-known configs.
  * Kept in sync with the Scala 2.13 version of this file: the only difference is the syntax of passing the config.
  */
final class CompileTimeValidationSpec extends MacroSuite {

  group("compile-time validations (jsoniter-scala parity)") {

    test("conflicting config flags") {
      compileErrors(
        "hearth.kindlings.jsoniterderivation.KindlingsJsonValueCodec.derived[Int](using hearth.kindlings.jsoniterderivation.JsoniterConfig.default.withDecodingOnly.withEncodingOnly)"
      ).check("'decodingOnly' and 'encodingOnly' cannot be 'true' simultaneously")
      compileErrors(
        "hearth.kindlings.jsoniterderivation.KindlingsJsonValueCodec.derived[List[hearth.kindlings.jsoniterderivation.ParityAdt]](using hearth.kindlings.jsoniterderivation.JsoniterConfig.default.withDiscriminator(\"type\").withCirceLikeObjectEncoding)"
      ).check("'discriminatorFieldName' should be 'None' when 'circeLikeObjectEncoding' is 'true'")
      compileErrors(
        "hearth.kindlings.jsoniterderivation.KindlingsJsonValueCodec.derived[hearth.kindlings.jsoniterderivation.ParityAAA](using hearth.kindlings.jsoniterderivation.JsoniterConfig.default.withAlwaysEmitDiscriminator)"
      ).check("'discriminatorFieldName' should not be 'None' when 'alwaysEmitDiscriminator' is 'true'")
      compileErrors(
        "hearth.kindlings.jsoniterderivation.KindlingsJsonValueCodec.derived[Int](using hearth.kindlings.jsoniterderivation.JsoniterConfig.default.withTransientEmpty.withRequireCollectionFields)"
      ).check("'requireCollectionFields' and 'transientEmpty' cannot be 'true' simultaneously")
      compileErrors(
        "hearth.kindlings.jsoniterderivation.KindlingsJsonValueCodec.derived[Int](using hearth.kindlings.jsoniterderivation.JsoniterConfig.default.withTransientDefault.withRequireDefaultFields)"
      ).check("'requireDefaultFields' and 'transientDefault' cannot be 'true' simultaneously")
    }

    test("field name collisions, also with the discriminator") {
      compileErrors(
        "hearth.kindlings.jsoniterderivation.KindlingsJsonValueCodec.derived[hearth.kindlings.jsoniterderivation.CollidingFields](using hearth.kindlings.jsoniterderivation.JsoniterConfig.default)"
      ).check("Duplicated JSON key(s) defined for")
      compileErrors(
        "hearth.kindlings.jsoniterderivation.KindlingsJsonValueCodec.derived[hearth.kindlings.jsoniterderivation.CamelFields](using hearth.kindlings.jsoniterderivation.JsoniterConfig.default.withSnakeCaseFieldNames)"
      ).check("'foo_bar'")
      compileErrors(
        "hearth.kindlings.jsoniterderivation.KindlingsJsonValueCodec.derived[hearth.kindlings.jsoniterderivation.CollidingAdt](using hearth.kindlings.jsoniterderivation.JsoniterConfig.default.withDiscriminator(\"type\"))"
      ).check("Duplicated JSON key(s) defined for")
    }

    test("a leaf derived on its own may have a field named like the discriminator (unless it writes it)") {
      val codec = KindlingsJsonValueCodec.derived[CollidingLeaf](using JsoniterConfig.default.withDiscriminator("type"))
      com.github.plokhotnyuk.jsoniter_scala.core.writeToString(CollidingLeaf("x"))(codec) ==> """{"type":"x"}"""
      compileErrors(
        "hearth.kindlings.jsoniterderivation.KindlingsJsonValueCodec.derived[hearth.kindlings.jsoniterderivation.CollidingLeaf](using hearth.kindlings.jsoniterderivation.JsoniterConfig.default.withDiscriminator(\"type\").withAlwaysEmitDiscriminator)"
      ).check("Duplicated JSON key(s) defined for")
    }

    test("duplicated discriminator values after mapping") {
      compileErrors(
        "hearth.kindlings.jsoniterderivation.KindlingsJsonValueCodec.derived[hearth.kindlings.jsoniterderivation.CollidingNames](using hearth.kindlings.jsoniterderivation.JsoniterConfig.default.withAdtLeafClassNameMapper(_ => \"same\"))"
      ).check("Duplicated discriminator defined for ADT base")
    }
  }

  group("deriveNestedClasses off (jsoniter-scala parity)") {

    test(
      "nested classes use implicit codecs; the derived type, its sealed cases, options, collections and tuples are derived"
    ) {
      val codec =
        KindlingsJsonValueCodec.derived[NestedOuter](using JsoniterConfig.default.withDeriveNestedClasses(false))
      val value = NestedOuter(NestedInner(1), Some(NestedInner(2)), List(NestedInner(3)), (4, "a"))
      val json = com.github.plokhotnyuk.jsoniter_scala.core.writeToString(value)(codec)
      json ==> """{"inner":{"x":1},"maybe":{"x":2},"all":[{"x":3}],"pair":[4,"a"]}"""
      com.github.plokhotnyuk.jsoniter_scala.core.readFromString(json)(codec) ==> value
      val adtCodec =
        KindlingsJsonValueCodec.derived[NestedAdt](using JsoniterConfig.default.withDeriveNestedClasses(false))
      com.github.plokhotnyuk.jsoniter_scala.core.writeToString[NestedAdt](NestedLeaf(NestedInner(5)))(adtCodec) ==>
        """{"NestedLeaf":{"inner":{"x":5}}}"""
      val treeCodec =
        KindlingsJsonValueCodec.derived[NestedTree](using JsoniterConfig.default.withDeriveNestedClasses(false))
      com.github.plokhotnyuk.jsoniter_scala.core.writeToString(NestedTree(1, List(NestedTree(2, Nil))))(treeCodec) ==>
        """{"value":1,"children":[{"value":2,"children":[]}]}"""
    }

    test("with a discriminator, implicit codecs of the sealed type's cases are not used") {
      val codec = KindlingsJsonValueCodec.derived[NestedCodecAdt](using
        JsoniterConfig.default.withDiscriminator("type").withDeriveNestedClasses(false)
      )
      com.github.plokhotnyuk.jsoniter_scala.core.writeToString[NestedCodecAdt](NestedCodecLeaf(1))(codec) ==>
        """{"type":"NestedCodecLeaf","z":1}"""
      com.github.plokhotnyuk.jsoniter_scala.core.readFromString[NestedCodecAdt]("""{"type":"NestedCodecLeaf","z":1}""")(
        codec
      ) ==> NestedCodecLeaf(1)
    }

    test("a nested class without an implicit codec is a compile error") {
      compileErrors(
        "hearth.kindlings.jsoniterderivation.KindlingsJsonValueCodec.derived[hearth.kindlings.jsoniterderivation.NestedWithoutCodec](using hearth.kindlings.jsoniterderivation.JsoniterConfig.default.withDeriveNestedClasses(false))"
      ).check(
        "No implicit 'JsonValueCodec' defined for 'hearth.kindlings.jsoniterderivation.NestedNoCodec'. Please provide an implicitly accessible codec for it or turn on the 'JsoniterConfig.deriveNestedClasses' option."
      )
    }
  }
}
