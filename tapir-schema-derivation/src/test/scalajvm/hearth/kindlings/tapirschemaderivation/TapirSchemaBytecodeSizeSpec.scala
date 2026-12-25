package hearth.kindlings.tapirschemaderivation

import hearth.MacroSuite
import hearth.kindlings.circederivation.Configuration
import sttp.tapir.{Schema, SchemaType}

/** Instances for a 100-field case class, derived in a class of their own so their bytecode can be measured. */
object TapirSchemaWideInstances {
  implicit private val config: Configuration = Configuration.default
  val schema: Schema[Wide] = KindlingsSchema.derived[Wide].schema
}

/** Guards against generated methods too large to be JIT-compiled and against class files that grow quadratically with
  * the number of fields (see `docs/research/generated-code-audit-2026-11.md`). JVM only: it reads the class files.
  */
final class TapirSchemaBytecodeSizeSpec extends MacroSuite {

  test("no method of the instances derived for a 100-field case class exceeds HotSpot's JIT limit") {
    val sizes = BytecodeSizes.methodSizes(TapirSchemaWideInstances.getClass)
    assert(sizes.map(_._3).sum > 1000, s"expected the derived instances' code, got: $sizes")
    val huge = sizes.filter(_._3 > BytecodeSizes.HugeMethodLimit)
    assert(huge.isEmpty, s"methods larger than ${BytecodeSizes.HugeMethodLimit} B: ${huge.mkString(", ")}")
  }

  test("the classes of the instances derived for a 100-field case class stay linear in the number of fields") {
    val sizes = BytecodeSizes.classFileSizes(TapirSchemaWideInstances.getClass)
    val total = sizes.map(_._2).sum
    assert(total < 64 * 1024, s"class files of $total B in total: ${sizes.mkString(", ")}")
  }

  test("the schema has every field") {
    TapirSchemaWideInstances.schema.schemaType match {
      case p: SchemaType.SProduct[?] => p.fields.map(_.name.name) ==> (0 until 100).map(i => s"f$i").toList
      case other                     => fail(s"expected a product schema, got $other")
    }
  }
}
