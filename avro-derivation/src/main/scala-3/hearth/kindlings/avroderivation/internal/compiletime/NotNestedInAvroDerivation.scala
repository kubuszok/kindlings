package hearth.kindlings.avroderivation
package internal.compiletime

/** On Scala 3 an avro derivation found by an implicit search inside another one is expanded as usual: nothing to guard.
  */
private[compiletime] trait NotNestedInAvroDerivation {

  protected def abortWhenNestedInAvroDerivation(@scala.annotation.unused macroName: String): Unit = ()
}
