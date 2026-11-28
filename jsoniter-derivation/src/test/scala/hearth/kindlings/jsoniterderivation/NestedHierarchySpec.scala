package hearth.kindlings.jsoniterderivation

import com.github.plokhotnyuk.jsoniter_scala.core.{readFromString, writeToString, JsonValueCodec}
import hearth.MacroSuite

/** A sealed hierarchy nested in a class (as in a test suite or a `.sc` script) with a case object in the companion of
  * the sealed trait. A codec refers to the case object's value: on Scala 2 that failed with "unable to find the outer
  * accessor symbol" until Hearth 0.4.5-33 (the case object was referred to as `InnerShape.this.Empty`).
  */
final class NestedHierarchySpec extends MacroSuite {

  sealed trait InnerShape
  object InnerShape {
    case object Empty extends InnerShape
  }
  final case class InnerCircle(r: Double) extends InnerShape

  test("sealed hierarchy nested in a class, case object in the companion, round-trips") {
    val codec: JsonValueCodec[InnerShape] = KindlingsJsonValueCodec.derived[InnerShape]
    val empty: InnerShape = InnerShape.Empty
    val circle: InnerShape = InnerCircle(1.0)
    readFromString(writeToString(empty)(codec))(codec) ==> empty
    readFromString(writeToString(circle)(codec))(codec) ==> circle
  }
}
