package hearth.kindlings.avroderivation

import hearth.{CrossMacro, CrossMacroBundle}
import internal.compiletime.SchemaForMacrosImpl
import org.apache.avro.Schema

private[avroderivation] trait AvroSchemaForCompanionCompat { this: AvroSchemaFor.type =>

  @CrossMacro
  def schemaOf[A](implicit config: AvroConfig): Schema =
    CrossMacroBundle[SchemaForMacrosImpl](_.deriveInlineSchema[A](config))

  @CrossMacro
  implicit def derived[A](implicit config: AvroConfig): AvroSchemaFor[A] =
    CrossMacroBundle[SchemaForMacrosImpl](_.deriveSchemaForEntryPoint[A](config))
}
