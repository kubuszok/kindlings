package hearth.kindlings.avroderivation

import hearth.MacroSuite
import hearth.kindlings.avroderivation.annotations.{avroName, avroNamespace, avroProp, avroScalePrecision}

/** Constants compiled in the same run as the derivations which read them (kubuszok/kindlings#437). */
object AvroAnnotationConstants {
  final val Final = "com.example.final"
  final val RecordName = "Event"
}

/** A member of a class instance, which compile-time evaluation never follows. */
class AvroAnnotationConstantsHolder {
  val namespace = "com.example.instance"
}

@avroNamespace(AvroAnnotationConstants.Final) case class AvroNsFromFinalVal(x: Int)
@avroName(AvroAnnotationConstants.RecordName) case class AvroNameFromFinalVal(x: Int)
case class AvroInnerOfFinalNs(y: Int)
case class AvroOuterWithFinalNs(@avroNamespace(AvroAnnotationConstants.Final) inner: AvroInnerOfFinalNs)

/** Named arguments in another order than the parameters: read by parameter name, not by position. */
case class AvroNamedArguments(
    @avroScalePrecision(scale = 2, precision = 10) amount: BigDecimal,
    @avroProp(value = "v", key = "k") tagged: String
)

final class AnnotationArgumentsSpec extends MacroSuite {

  group("annotation arguments (#437)") {

    test("a final val constant compiled in the same run is used") {
      AvroSchemaFor.schemaOf[AvroNsFromFinalVal].getNamespace ==> "com.example.final"
      AvroSchemaFor.schemaOf[AvroNameFromFinalVal].getName ==> "Event"
      AvroSchemaFor.schemaOf[AvroOuterWithFinalNs].getField("inner").schema.getNamespace ==> "com.example.final"
    }

    test("named arguments are read by parameter name, whatever their order") {
      val schema = AvroSchemaFor.schemaOf[AvroNamedArguments]
      val amount = schema.getField("amount").schema.getLogicalType.asInstanceOf[org.apache.avro.LogicalTypes.Decimal]
      amount.getPrecision ==> 10
      amount.getScale ==> 2
      schema.getField("tagged").getProp("k") ==> "v"
    }

    test("an argument which cannot be evaluated fails the derivation instead of being ignored") {
      compileErrors(
        """
        @hearth.kindlings.avroderivation.annotations.avroNamespace(new hearth.kindlings.avroderivation.AvroAnnotationConstantsHolder().namespace)
        case class AvroNsFromInstanceMember(x: Int)
        hearth.kindlings.avroderivation.AvroSchemaFor.schemaOf[AvroNsFromInstanceMember]
        """
      ).check(
        "could not be evaluated at compile time",
        "Use a literal, or a constant"
      )
    }
  }
}
