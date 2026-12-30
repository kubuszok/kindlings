package hearth.kindlings.jsoniterderivation

private[jsoniterderivation] trait KindlingsJsonCodecCompanionPlatform { this: KindlingsJsonCodec.type =>

  inline given derived[A](using config: JsoniterConfig): KindlingsJsonCodec[A] =
    internal.runtime.JsoniterDerivationUtils
      .jsonCodec[A](
        KindlingsJsonValueCodec.derived[A],
        deriveKeyCodec[A]
      )
      .asInstanceOf[KindlingsJsonCodec[A]]
}
