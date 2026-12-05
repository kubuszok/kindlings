package hearth.kindlings.tapirschemaderivation

import hearth.MacroSuite
import hearth.kindlings.jsoniterjson.Json
import sttp.tapir.{Schema, SchemaType}

final case class TsJsonBox(name: String, data: Json)
final case class TsJsonOptionalBox(data: Option[Json])
final case class TsJsonListBox(values: List[Json])

object TsJsonAsString {
  implicit val jsonAsString: Schema[Json] = Schema.string[Json]
}

/** `kindlings-jsoniter-json`'s `Json` is written as any JSON value, so its schema is tapir's `Schema.any` (no type, no
  * `oneOf` of the AST's cases), wherever it occurs.
  */
final class JsonAstSchemaSpec extends MacroSuite {

  private def assertAny(schema: Schema[?]): Unit = schema.schemaType match {
    case c: SchemaType.SCoproduct[?] =>
      assertEquals(c.subtypes, Nil)
      assertEquals(c.discriminator, None)
    case other => fail(s"Expected Schema.any (an empty SCoproduct), got: $other")
  }

  private def field[A](schema: Schema[A], name: String): Schema[?] = schema.schemaType match {
    case p: SchemaType.SProduct[A] => p.fields.find(_.name.name == name).getOrElse(fail(s"no $name field")).schema
    case other                     => fail(s"Expected SProduct, got: $other")
  }

  test("Json derived on its own is Schema.any") {
    val schema = KindlingsSchema.derived[Json].schema
    assertAny(schema)
    assertEquals(schema.name, None)
  }

  test("a Json field is a required Schema.any") {
    val data = field(KindlingsSchema.derived[TsJsonBox].schema, "data")
    assertAny(data)
    assertEquals(data.isOptional, false)
  }

  test("an Option[Json] field is an optional Schema.any") {
    val data = field(KindlingsSchema.derived[TsJsonOptionalBox].schema, "data")
    assertEquals(data.isOptional, true)
    data.schemaType match {
      case o: SchemaType.SOption[?, ?] => assertAny(o.element)
      case other                       => fail(s"Expected SOption, got: $other")
    }
  }

  test("a List[Json] field is an array of Schema.any") {
    field(KindlingsSchema.derived[TsJsonListBox].schema, "values").schemaType match {
      case a: SchemaType.SArray[?, ?] => assertAny(a.element)
      case other                      => fail(s"Expected SArray, got: $other")
    }
  }

  test("an implicit Schema[Json] in scope wins over the built-in one") {
    import TsJsonAsString.jsonAsString
    val data = field(KindlingsSchema.derived[TsJsonBox].schema, "data")
    assert(data.schemaType.isInstanceOf[SchemaType.SString[?]], data.schemaType.toString)
  }
}
