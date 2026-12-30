package hearth.kindlings.circederivation

private[circederivation] trait KindlingsDecoderCompanionPlatform {
  this: KindlingsDecoder.type =>

  /** Like Scala 3 core circe's `ConfiguredDecoder.derive(...)`: the configuration given as named arguments. */
  inline def derive[A](
      transformMemberNames: String => String = Configuration.default.transformMemberNames,
      transformConstructorNames: String => String = Configuration.default.transformConstructorNames,
      useDefaults: Boolean = Configuration.default.useDefaults,
      discriminator: Option[String] = Configuration.default.discriminator,
      strictDecoding: Boolean = Configuration.default.strictDecoding,
      enumAsStrings: Boolean = Configuration.default.enumAsStrings,
      unwrapValueClasses: Boolean = Configuration.default.unwrapValueClasses
  ): KindlingsDecoder[A] =
    derived[A](using
      Configuration(
        transformMemberNames,
        transformConstructorNames,
        useDefaults,
        discriminator,
        strictDecoding,
        enumAsStrings,
        unwrapValueClasses
      )
    )

  /** Like Scala 3 core circe's `ConfiguredEnumDecoder.derive(transformConstructorNames)`: a sum of singletons (case
    * objects, parameterless enum cases, also nested) decoded from the (transformed) names of its cases, i.e.
    * `enumAsStrings`.
    */
  inline def deriveEnum[A](transformConstructorNames: String => String): KindlingsDecoder[A] =
    derived[A](using Configuration(transformConstructorNames = transformConstructorNames, enumAsStrings = true))

  /** [[deriveEnum]] with the default (identity) constructor names. (An overload rather than a default argument, so that
    * the configuration is known at compile time.)
    */
  inline def deriveEnum[A](): KindlingsDecoder[A] = derived[A](using Configuration(enumAsStrings = true))
}
