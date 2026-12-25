package hearth.kindlings.circederivation

import hearth.MacroSuite
import hearth.kindlings.circederivation.annotations.fieldName
import io.circe.Json

/** Constants compiled in the same run as the derivations which read them (kubuszok/kindlings#437). */
object CirceAnnotationConstants {
  final val Final = "order_id"
}

/** A member of a class instance, which compile-time evaluation never follows. */
class CirceAnnotationConstantsHolder {
  val name = "order_id"
}

case class CirceRenamedByFinalVal(@fieldName(CirceAnnotationConstants.Final) id: Int)

final class AnnotationArgumentsSpec extends MacroSuite {

  group("annotation arguments (#437)") {

    test("a final val constant compiled in the same run is used") {
      KindlingsEncoder.derived[CirceRenamedByFinalVal].apply(CirceRenamedByFinalVal(1)) ==>
        Json.obj("order_id" -> Json.fromInt(1))
    }

    test("an argument which cannot be evaluated fails the derivation instead of being ignored") {
      compileErrors(
        """
        case class CirceRenamedByInstanceMember(
          @hearth.kindlings.circederivation.annotations.fieldName(new hearth.kindlings.circederivation.CirceAnnotationConstantsHolder().name) id: Int
        )
        hearth.kindlings.circederivation.KindlingsEncoder.derived[CirceRenamedByInstanceMember]
        """
      ).check(
        "could not be evaluated at compile time",
        "Use a literal, or a constant"
      )
    }
  }
}
