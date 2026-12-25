package hearth.kindlings.oracle.jsoniter

import java.time.{Instant, LocalDate}
import java.util.UUID

// Fixtures of jsoniter-scala's `JsonCodecMakerCirceLikeSpec` (v2.45.0, `CirceLikeConformance`): `makeCirceLike` codecs
// decoding and encoding like circe's default derivation, for `JsoniterUpstreamSpecOracleSpec`.
object JUCirceLike {
  final case class Numbers(b: Byte, s: Short, i: Int, l: Long, f: Float, d: Double, bi: BigInt, bd: BigDecimal)

  final case class Others(b: Boolean, c: Char, s: String, u: UUID, ld: LocalDate, in: Instant, t: (Int, String))

  final case class Options(o: Option[Int], i_o: Option[Option[Int]], loo: List[Option[Option[Int]]])

  final case class Collections(l: List[Int], v: Vector[String], s: Set[Int], m: Map[String, Int], im: Map[Int, String])

  final case class Defaults(l: List[Int] = List(1), o: Option[Int] = Some(2), i: Int = 3, s: String = "VVV")

  final case class Empty()

  sealed trait Adt
  case object AdtObject extends Adt
  final case class AdtClass(x: Int) extends Adt
  sealed trait NestedAdt extends Adt
  case object NestedAdtObject extends NestedAdt
  final case class NestedAdtClass(y: Int) extends NestedAdt

  final case class Outer(a: Adt, e: Empty, o: Option[Adt])
}
