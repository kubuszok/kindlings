package hearth.kindlings.jsoniterderivation
package internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import hearth.kindlings.jsoniterderivation.{JsoniterConfig, KindlingsJsonCodec, KindlingsJsonValueCodec}
import hearth.std.StdExtensions
import com.github.plokhotnyuk.jsoniter_scala.core.{JsonKeyCodec, JsonReaderException}

/** Entry points of the codec macros, apart from [[CodecMacrosImpl]]: Scala 2 ignores every `@nowarn` in a
  * macro-annotated class when unused code is checked after macro expansion, and the derivation code relies on them.
  */
@CrossMacroBundle
private[jsoniterderivation] trait CodecMacros {
  this: MacroCommons & StdExtensions & AnnotationSupport & ConfigBinding & CodecMacrosPlatform =>

  def derived[A: Type](config: Expr[JsoniterConfig]): Expr[KindlingsJsonValueCodec[A]] =
    withConfigBound(config)(deriveCodecTypeClass[A](_))

  def derivedJsonCodec[A: Type](config: Expr[JsoniterConfig]): Expr[KindlingsJsonCodec[A]] =
    withConfigBound(config)(deriveJsonCodecTypeClass[A](_))

  def deriveKeyCodec[A: Type](config: Expr[JsoniterConfig]): Expr[JsonKeyCodec[A]] =
    withConfigBound(config)(deriveKeyCodecTypeClass[A](_))

  def writeToString[A: Type](value: Expr[A])(config: Expr[JsoniterConfig]): Expr[String] =
    withConfigAndArgBound(config, value)(deriveInlineWriteToString[A](_, _))

  def readFromString[A: Type](json: Expr[String])(config: Expr[JsoniterConfig]): Expr[Either[JsonReaderException, A]] =
    withConfigAndArgBound(config, json)(deriveInlineReadFromString[A](_, _))

  def toJsonString[A: Type](value: Expr[A], config: Expr[JsoniterConfig]): Expr[String] =
    writeToString[A](value)(config)

  def fromJsonString[A: Type](json: Expr[String], config: Expr[JsoniterConfig]): Expr[Either[JsonReaderException, A]] =
    readFromString[A](json)(config)
}
