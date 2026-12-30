package hearth.kindlings.derivation.compiletime

import hearth.MacroCommons

/** Lists of expressions built as FLAT code. Dispatches on names and chains of `else`s are Hearth's
  * `MatchCase.matchOnValues` and `Expr.foldRightChunked`, concatenations `Expr.concatLists`.
  */
trait FlatLists { this: MacroCommons =>

  /** `{ s1; s2; ...; sN }`: the statements in order, as a balanced tree of blocks (depth `log2(n)`).
    *
    * Not a `foldLeft` with `{ acc; s }`: that puts every earlier statement one block deeper, so the tree is as deep as
    * there are statements (one per field) - the depth that made wide types overflow the compiler's stack and Scala
    * 3.10's recursion limit with `::`. Nested blocks of statements compile to the same bytecode as a flat block.
    */
  def statementsBlock(statements: List[Expr[Unit]]): Expr[Unit] = {
    implicit val UnitT: Type[Unit] = Type.of[Unit]
    def balanced(parts: Vector[Expr[Unit]]): Expr[Unit] = parts.size match {
      case 0 => Expr.quote(())
      case 1 => parts.head
      case n =>
        val (left, right) = parts.splitAt(n / 2)
        Expr.quote {
          Expr.splice(balanced(left))
          Expr.splice(balanced(right))
        }
    }
    balanced(statements.toVector)
  }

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
