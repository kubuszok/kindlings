package hearth.kindlings.derivation.compiletime

import hearth.MacroCommons

/** Lists of expressions built as FLAT code. Dispatches on names and chains of `else`s are Hearth's
  * `MatchCase.matchOnValues` and `Expr.foldRightChunked`, concatenations `Expr.concatLists`.
  */
trait FlatLists { this: MacroCommons =>

  /** `List(e1, e2, ..., eN)`: FLAT code, with the items evaluated in order.
    *
    * Not a `foldRight` with `::`: `x :: rest` is desugared to `{ val elem = x; rest.::(elem) }`, so every item puts the
    * rest of the list a few tree levels deeper, and Scala 3.10 limits the depth of the recursion in the compiler
    * (`-Xmax-fuel`) - derivations for types with ~100 fields did not compile.
    */
  def listOf[A: Type](items: List[Expr[A]]): Expr[List[A]] =
    if (items.isEmpty) Expr.quote(List.empty[A])
    else Expr.quote(List[A](Expr.splice(VarArgs.from[A](items))*))
}
