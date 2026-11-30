package hearth.kindlings.circederivation

import hearth.MacroSuite
import io.circe.{Decoder, Json}

/** A smart constructor guards the invariant: nothing outside the companion may call the constructor. */
final case class CirceSmartEmail private (value: String)
object CirceSmartEmail {
  def from(s: String): Option[CirceSmartEmail] = if (s.contains("@")) Some(new CirceSmartEmail(s)) else None
}

/** Derived inside the companion, where the private constructor is accessible. */
final case class CirceCompanionEmail private (value: String)
object CirceCompanionEmail {
  def apply(s: String): CirceCompanionEmail = new CirceCompanionEmail(s)
  implicit val decoder: Decoder[CirceCompanionEmail] = KindlingsDecoder.derived[CirceCompanionEmail]
}

/** Accessible from the whole package (where the specs are). */
final case class CircePackageEmail private[circederivation] (value: String)
final case class CircePackageMarker private[circederivation] ()

final case class CirceUserWithCompanionEmail(email: CirceCompanionEmail)
final case class CirceUserWithSmartEmail(name: String, email: CirceSmartEmail)

final class InaccessibleConstructorSpec extends MacroSuite {

  group("a case class whose constructor is not accessible at the derivation site") {

    test("cannot be decoded: a clear derivation error instead of bypassing the smart constructor") {
      compileErrors(
        """
        hearth.kindlings.circederivation.KindlingsDecoder.derived[hearth.kindlings.circederivation.CirceSmartEmail]
        """
      ).check(
        "Cannot construct hearth.kindlings.circederivation.CirceSmartEmail",
        "primary constructor is not accessible here, so a Decoder cannot be derived"
      )
    }

    test("as a field: the error names the field's type") {
      compileErrors(
        """
        hearth.kindlings.circederivation.KindlingsDecoder.derived[
          hearth.kindlings.circederivation.CirceUserWithSmartEmail
        ]
        """
      ).check(
        "Cannot construct hearth.kindlings.circederivation.CirceSmartEmail",
        "primary constructor is not accessible here"
      )
    }

    test("can still be encoded (encoders only read fields)") {
      val email = CirceSmartEmail.from("a@b.c").get
      KindlingsEncoder.encode(email) ==> Json.obj("value" -> Json.fromString("a@b.c"))
    }
  }

  group("a case class whose constructor is accessible at the derivation site") {

    test("derived inside the companion object") {
      CirceCompanionEmail.decoder.decodeJson(Json.obj("value" -> Json.fromString("a@b.c"))) ==>
        Right(CirceCompanionEmail("a@b.c"))
    }

    test("the companion's instance is used for a field") {
      KindlingsDecoder.decode[CirceUserWithCompanionEmail](
        Json.obj("email" -> Json.obj("value" -> Json.fromString("a@b.c")))
      ) ==> Right(CirceUserWithCompanionEmail(CirceCompanionEmail("a@b.c")))
    }

    test("a private[pkg] constructor, derived inside the package") {
      KindlingsDecoder.decode[CircePackageEmail](Json.obj("value" -> Json.fromString("a@b.c"))) ==>
        Right(new CircePackageEmail("a@b.c"))
      KindlingsDecoder.decode[CircePackageMarker](Json.obj()) ==> Right(new CircePackageMarker())
    }

    test("a user-provided instance wins") {
      implicit val decoder: Decoder[CirceSmartEmail] =
        Decoder[String].emap(s => CirceSmartEmail.from(s).toRight(s"invalid email: $s"))
      KindlingsDecoder.decode[CirceUserWithSmartEmail](
        Json.obj("name" -> Json.fromString("Ann"), "email" -> Json.fromString("a@b.c"))
      ) ==> Right(CirceUserWithSmartEmail("Ann", CirceSmartEmail.from("a@b.c").get))
    }
  }
}
