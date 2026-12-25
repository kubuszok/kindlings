package hearth.kindlings.jsoniterderivation

// Types for `deriveNestedClasses` (off: nested classes need implicit codecs, as circe's semi-automatic derivation).

final case class NestedInner(x: Int)
object NestedInner {
  implicit val codec: com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec[NestedInner] =
    KindlingsJsonValueCodec.derived[NestedInner]
}

final case class NestedNoCodec(y: Int)

final case class NestedOuter(
    inner: NestedInner,
    maybe: Option[NestedInner],
    all: List[NestedInner],
    pair: (Int, String)
)

final case class NestedWithoutCodec(value: NestedNoCodec)

sealed trait NestedAdt
final case class NestedLeaf(inner: NestedInner) extends NestedAdt
case object NestedEmpty extends NestedAdt

final case class NestedTree(value: Int, children: List[NestedTree])

sealed trait NestedCodecAdt
final case class NestedCodecLeaf(z: Int) extends NestedCodecAdt
object NestedCodecLeaf {
  implicit val codec: com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec[NestedCodecLeaf] =
    new com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec[NestedCodecLeaf] {
      def nullValue: NestedCodecLeaf = null
      def decodeValue(
          in: com.github.plokhotnyuk.jsoniter_scala.core.JsonReader,
          default: NestedCodecLeaf
      ): NestedCodecLeaf =
        in.decodeError("the leaf's own codec")
      def encodeValue(x: NestedCodecLeaf, out: com.github.plokhotnyuk.jsoniter_scala.core.JsonWriter): Unit =
        out.writeVal("the leaf's own codec")
    }
}
