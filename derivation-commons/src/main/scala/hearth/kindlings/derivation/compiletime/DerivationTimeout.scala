package hearth.kindlings.derivation.compiletime

trait DerivationTimeout extends FlatLists {
  this: hearth.MacroCommons =>

  protected def derivationSettingsNamespace: String

  protected lazy val derivationTimeout: scala.concurrent.duration.FiniteDuration =
    (for {
      data <- Environment.typedSettings.toOption
      moduleSettings <- data.get(derivationSettingsNamespace)
      timeoutData <- moduleSettings.get("timeout")
      duration <- durationOf(timeoutData)
    } yield duration).getOrElse(DerivationTimeout.Default)

  /** A plain number is seconds; otherwise whatever `scala.concurrent.duration.Duration` parses (`30s`, `5000ms`, `1m`,
    * `500 millis`, `1.5s`, `2 minutes`, `1h`), via Hearth's `Data#asFiniteDuration`. Non-positive or unrecognised
    * values are reported as warnings and fall back to the default.
    */
  private def durationOf(timeoutData: hearth.data.Data): Option[scala.concurrent.duration.FiniteDuration] = {
    import scala.concurrent.duration.*
    val shown = timeoutData.asString.getOrElse(timeoutData.toString)
    def positive(duration: FiniteDuration): Option[FiniteDuration] =
      if (duration > Duration.Zero) Some(duration)
      else {
        Environment.reportWarn(
          s"$derivationSettingsNamespace.timeout: value must be positive, got '$shown'. " +
            s"Using default of ${DerivationTimeout.Default.toSeconds}s."
        )
        None
      }
    timeoutData.asLong.orElse(timeoutData.asInt.map(_.toLong)) match {
      case Some(seconds) => positive(seconds.seconds)
      case None          =>
        timeoutData.asFiniteDuration match {
          case Some(duration) => positive(duration)
          case None           =>
            Environment.reportWarn(
              s"$derivationSettingsNamespace.timeout: unrecognized format '$shown'. " +
                s"Expected formats: 30, 30s, 5000ms, 1m. " +
                s"Using default of ${DerivationTimeout.Default.toSeconds}s."
            )
            None
        }
    }
  }
}

object DerivationTimeout {

  val Default: scala.concurrent.duration.FiniteDuration =
    scala.concurrent.duration.FiniteDuration(5, java.util.concurrent.TimeUnit.SECONDS)
}
