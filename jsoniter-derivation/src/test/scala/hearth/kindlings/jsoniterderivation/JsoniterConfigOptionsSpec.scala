package hearth.kindlings.jsoniterderivation

import hearth.MacroSuite

/** The options of jsoniter-scala 2.43-2.45 kept outside of `JsoniterConfig`'s constructor (binary compatibility): their
  * defaults, setters, `copy`, equality and `toString`, and the presets that set them.
  */
final class JsoniterConfigOptionsSpec extends MacroSuite {

  group("JsoniterConfig options of jsoniter-scala 2.43-2.45") {

    test("defaults are jsoniter-scala's") {
      val c = JsoniterConfig.default
      c.useDefaultForNullOrEmpty ==> true
      c.allowNullForCollections ==> true
      c.allowStringifiedNumbers ==> false
      c.allowDecimalNotationForIntegers ==> false
      c.distinguishNullAndMissingNestedOptions ==> true
      c.deriveNestedClasses ==> true
      // only options that differ from their defaults are shown
      c.toString.contains("deriveNestedClasses") ==> false
    }

    test("setters change only their option, copy keeps them, equality and toString see them") {
      val c = JsoniterConfig.default
        .withUseDefaultForNullOrEmpty(false)
        .withAllowNullForCollections(false)
        .withAllowStringifiedNumbers
        .withAllowDecimalNotationForIntegers
        .withDistinguishNullAndMissingNestedOptions(false)
        .withDeriveNestedClasses(false)
      c.useDefaultForNullOrEmpty ==> false
      c.allowNullForCollections ==> false
      c.allowStringifiedNumbers ==> true
      c.allowDecimalNotationForIntegers ==> true
      c.distinguishNullAndMissingNestedOptions ==> false
      c.deriveNestedClasses ==> false
      val copied = c.copy(transientNone = true)
      copied.allowStringifiedNumbers ==> true
      copied.deriveNestedClasses ==> false
      copied.transientNone ==> true
      (c == JsoniterConfig.default) ==> false
      (c.withUseDefaultForNullOrEmpty(true) == c) ==> false
      (c.copy() == c) ==> true
      (c.copy().hashCode == c.hashCode) ==> true
      (c.hashCode == JsoniterConfig.default.hashCode) ==> false
      c.toString.endsWith(
        ",useDefaultForNullOrEmpty=false,allowNullForCollections=false,allowStringifiedNumbers=true," +
          "allowDecimalNotationForIntegers=true,distinguishNullAndMissingNestedOptions=false,deriveNestedClasses=false)"
      ) ==> true
      c.withDeriveNestedClasses(true).withUseDefaultForNullOrEmpty(true).deriveNestedClasses ==> true
    }

    test("makeCirceLike and makeCirceLikeSnakeCased match jsoniter-scala 2.43+") {
      for (c <- List(JsoniterConfig.makeCirceLike, JsoniterConfig.makeCirceLikeSnakeCased)) {
        c.requireCollectionFields ==> true
        c.requireDefaultFields ==> true
        c.checkFieldDuplication ==> false
        c.skipNestedOptionValues ==> true
        c.allowNullForCollections ==> false
        c.useDefaultForNullOrEmpty ==> false
        c.allowStringifiedNumbers ==> true
        c.allowDecimalNotationForIntegers ==> true
        c.distinguishNullAndMissingNestedOptions ==> false
        c.deriveNestedClasses ==> true
        JsoniterConfig.configError(c) ==> None
      }
    }
  }
}
