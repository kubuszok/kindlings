package hearth.kindlings.circederivation

private[circederivation] trait KindlingsEncoderCompanionPlatform { this: KindlingsEncoder.type =>

  /** Like Scala 3 core circe's `ConfiguredEncoder.derive(...)`: the configuration given as named arguments. */
  inline def derive[A](
      transformMemberNames: String => String = Configuration.default.transformMemberNames,
      transformConstructorNames: String => String = Configuration.default.transformConstructorNames,
      discriminator: Option[String] = Configuration.default.discriminator,
      enumAsStrings: Boolean = Configuration.default.enumAsStrings,
      unwrapValueClasses: Boolean = Configuration.default.unwrapValueClasses
  ): KindlingsEncoder[A] =
    derived[A](using
      Configuration(
        transformMemberNames,
        transformConstructorNames,
        discriminator = discriminator,
        enumAsStrings = enumAsStrings,
        unwrapValueClasses = unwrapValueClasses
      )
    )

  /** Like Scala 3 core circe's `ConfiguredEnumEncoder.derive(transformConstructorNames)`: a sum of singletons (case
    * objects, parameterless enum cases, also nested) encoded as the (transformed) names of its cases, i.e.
    * `enumAsStrings`.
    */
  inline def deriveEnum[A](transformConstructorNames: String => String): KindlingsEncoder[A] =
    derived[A](using Configuration(transformConstructorNames = transformConstructorNames, enumAsStrings = true))

  /** [[deriveEnum]] with the default (identity) constructor names. (An overload rather than a default argument, so that
    * the configuration is known at compile time.)
    */
  inline def deriveEnum[A](): KindlingsEncoder[A] = derived[A](using Configuration(enumAsStrings = true))
}
