package hearth.kindlings.derivation.compiletime

import hearth.MacroCommons
import hearth.fp.data.NonEmptyList

/** Scala 3 union types with `Null` (`T | Null`, the "nullable" types of jsoniter-scala). */
trait NullableUnions { this: MacroCommons =>

  /** `T` for `T | Null` (all the members of the union but `Null`); `None` for other types, and always on Scala 2. */
  protected def nullableUnionUnderlying[A: Type]: Option[??] = {
    implicit val NullT: Type[Null] = Type.of[Null]
    Type.unionMembers[A].flatMap { members =>
      val (nulls, others) = members.partition(_.Underlying =:= Type[Null])
      if (nulls.isEmpty) None else NonEmptyList.fromList(others).flatMap(Type.unionOf)
    }
  }
}
