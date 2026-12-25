package hearth.kindlings.tapirschemaderivation.internal.compiletime

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.std.*

import hearth.kindlings.jsonschemaconfigs.JsonSchemaConfigs
import hearth.kindlings.tapirschemaderivation.internal.runtime.TapirSchemaUtils
import sttp.tapir.Schema
import sttp.tapir.Schema.SName

/** The schema of a sum whose nested sealed hierarchies the JSON library flattens (see [[SchemaSubtypeFlattening]]). */
trait SchemaFlattenedEnumImpl extends SchemaSubtypeFlattening {
  this: SchemaMacrosImpl & MacroCommons & StdExtensions & JsonSchemaConfigs & AnnotationSupport =>

  @scala.annotation.nowarn("msg=is never used")
  protected def deriveFlattenedEnumSchema[A: SchemaCtx](e: Enum[A])(
      sNameExpr: Expr[SName],
      typeAnnsExpr: Expr[List[Any]]
  ): MIO[Expr[Schema[A]]] = {
    implicit val SchemaA: Type[Schema[A]] = TsTypes.TapirSchemaOf[A]
    implicit val Utils: Type[TapirSchemaUtils.type] = TsTypes.SchemaTypeUtils
    implicit val stringT: Type[String] = TsTypes.StringType

    val discriminatorExpr: Expr[Option[String]] = sctx.jsonCfg.discriminatorFieldName
    val enumAsStringsExpr: Expr[Boolean] = sctx.jsonCfg.enumAsStrings
    val wrapNonObjects: Boolean = sctx.jsonCfg.wrapsNonObjectSubtypesWithDiscriminator
    val wrappedExpr: Expr[Boolean] = sctx.jsonCfg.wrapsSubtypesWithoutDiscriminator

    val allCases = enumCasesOf(e).expandAll // computed once: it flattens the whole hierarchy
    def schemaOf(tpe: ??): MIO[Expr[Schema[Any]]] = {
      import tpe.Underlying as T
      implicit val SchemaT: Type[Schema[T]] = TsTypes.TapirSchemaOf[T]
      deriveSchemaOfCase[A, T](allCases)(using sctx.nest[T]).map { schema =>
        Expr.quote(Expr.splice(schema).asInstanceOf[Schema[Any]])
      }
    }

    // The subtypes' schemas and names, an intermediate with its own instance as one subtype or (when its instance is a
    // derived sum instance, known at runtime) as its own subtypes.
    def segments(entries: List[SubtypeEntry]): MIO[(Expr[List[Schema[Any]]], Expr[List[String]])] =
      entries
        .foldLeft(MIO.pure(List.empty[(Expr[List[Schema[Any]]], Expr[List[String]])])) { (accMIO, entry) =>
          accMIO.flatMap { acc =>
            val fragment: MIO[(Expr[List[Schema[Any]]], Expr[List[String]])] = entry match {
              case SubtypeEntry.Leaf(name, tpe) =>
                schemaOf(tpe).map { schema =>
                  val nameExpr = sctx.jsonCfg.resolveConstructorName(name)
                  (Expr.quote(List(Expr.splice(schema))), Expr.quote(List(Expr.splice(nameExpr))))
                }
              case SubtypeEntry.Intermediate(name, tpe, flattened, inner) =>
                for {
                  innerSegments <- segments(inner)
                  schema <- schemaOf(tpe)
                } yield {
                  val nameExpr = sctx.jsonCfg.resolveConstructorName(name)
                  val innerSchemas = innerSegments._1
                  val innerNames = innerSegments._2
                  (
                    Expr.quote(if (Expr.splice(flattened)) Expr.splice(innerSchemas) else List(Expr.splice(schema))),
                    Expr.quote(if (Expr.splice(flattened)) Expr.splice(innerNames) else List(Expr.splice(nameExpr)))
                  )
                }
            }
            fragment.map(_ :: acc)
          }
        }
        .map { reversed =>
          val fragments = reversed.reverse
          // balanced concatenations, not a chain nested once per subtype (Hearth's `Expr.concatLists`)
          implicit val SchemaAnyT: Type[Schema[Any]] = Type.of[Schema[Any]]
          (Expr.concatLists[Schema[Any]](fragments.map(_._1)), Expr.concatLists[String](fragments.map(_._2)))
        }

    // With string encoding, the leaves are written by name, whatever the intermediates' instances (like circe's
    // ConfiguredEnumCodec).
    val leaves = subtypeLeaves(e)
    val leafSingletons: Option[Expr[List[A]]] = {
      val values = leaves.map { case (_, leaf) =>
        import leaf.Underlying as L
        SingletonValue.parse[L].toEither.toOption.map(sv => Expr.quote(Expr.splice(sv.singletonExpr).asInstanceOf[A]))
      }
      if (values.forall(_.isDefined)) Some(listOf[A](values.flatten)) else None
    }
    val leafNamesExpr: Expr[List[String]] =
      listOf[String](leaves.map { case (name, _) => sctx.jsonCfg.resolveConstructorName(name) })

    segments(flattenedSubtypes(e, sctx.jsonCfg)).flatMap { segs =>
      val subtypesListExpr = segs._1
      val resolvedNamesListExpr = segs._2
      val coproductExpr: Expr[Schema[A]] = Expr.quote {
        TapirSchemaUtils.coproductSchema[A](
          Expr.splice(sNameExpr),
          Expr.splice(subtypesListExpr),
          Expr.splice(discriminatorExpr),
          Expr.splice(resolvedNamesListExpr),
          Expr.splice(Expr(wrapNonObjects)),
          Expr.splice(wrappedExpr)
        )
      }
      val rawSchemaExpr: Expr[Schema[A]] = leafSingletons match {
        case Some(singletonValuesExpr) =>
          Expr.quote {
            if (Expr.splice(enumAsStringsExpr))
              TapirSchemaUtils.stringEnumSchema[A](
                Expr.splice(sNameExpr),
                Expr.splice(singletonValuesExpr),
                Expr.splice(leafNamesExpr)
              )
            else Expr.splice(coproductExpr)
          }
        case None => coproductExpr
      }
      setCachedAndGet[A](
        sctx.cache,
        Expr.quote(TapirSchemaUtils.enrichSchema[A](Expr.splice(rawSchemaExpr), Expr.splice(typeAnnsExpr)))
      )
    }
  }
}
