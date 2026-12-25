package hearth.kindlings.derivation.compiletime

import hearth.MacroCommons
import hearth.fp.data.NonEmptyVector
import hearth.fp.syntax.*

/** Dispatches on a `String` (the name of a subtype, an enum symbol, a record name...) with FLAT code: one `match` with
  * one `case` per subtype, instead of `if (name == a) .. else if (name == b) .. else ..` nested once per subtype.
  *
  * Why: a nested `else` is one more level of the tree for every subtype, and both the compiler phases which walk the
  * tree recursively (staging, `changeOwner` inside the macro itself, ...) and the stack of whoever compiles the
  * derivation then need a frame per level: 250+ subtypes overflowed the default `-Xss` (kubuszok/kindlings#409
  * follow-up). A `match` is as deep as its widest case, whatever the number of cases, and with string literal patterns
  * both compilers emit a `hashCode` switch instead of a chain of `equals` calls.
  */
trait FlatNameDispatch { this: MacroCommons =>

  /** `scrutinee match { case <name0> => <result0>; case <name1> => <result1>; ...; case _ => <default> }`.
    *
    * The names are usually string literals (a literal pattern - a switch); an expression computed at runtime is
    * compared with `==` in a guard of its own case. The first case wins, as in the chain of `if`s: a name that a
    * previous case already has as a literal is dropped (it would be an unreachable case).
    */
  def matchOnName[A: Type](
      scrutinee: Expr[String],
      cases: List[(Expr[String], Expr[A])],
      default: Expr[A],
      chunkSize: Int = 32
  ): Expr[A] = {
    implicit val StringT: Type[String] = Type.of[String]
    val seen = scala.collection.mutable.Set.empty[String]
    val unique = cases.filter { case (name, _) =>
      Expr.StringExprCodec.fromExpr(name) match {
        case Some(literal) => seen.add(literal)
        case None          => true
      }
    }
    if (unique.size <= chunkSize) matchOnceOnName[A](scrutinee, unique, default)
    else
      // One `match` with hundreds of cases is a method too large for the JIT (HugeMethodLimit, 8000 bytes: it would be
      // interpreted for ever), so a long list of cases is cut into `match`es of `chunkSize` cases, each one a local
      // def, whose `case _` calls the next one: `n / chunkSize` pieces, but the tree stays as flat as the pieces are
      // wide (each one is called from the previous one, not nested in it).
      ValDefs.createVal[String](scrutinee, FreshName.FromPrefix("name")).use { nameVal =>
        var cache = ValDefsCache.empty
        var next: Expr[A] = default
        unique.grouped(chunkSize).toList.zipWithIndex.reverse.foreach { case (chunk, index) =>
          val body = matchOnceOnName[A](nameVal, chunk, next)
          val key = s"nameChunk$index"
          cache = ValDefBuilder.ofDef0[A](FreshName.FromPrefix("dispatchNames")).buildCachedWith(cache, key)(_ => body)
          next = cache.get0Ary[A](key).get
        }
        cache.toValDefs.use(_ => next)
      }
  }

  private def matchOnceOnName[A: Type](
      scrutinee: Expr[String],
      cases: List[(Expr[String], Expr[A])],
      default: Expr[A]
  ): Expr[A] = {
    implicit val StringT: Type[String] = Type.of[String]
    val matchCases = cases.map { case (name, result) =>
      MatchCase.eqValue[String](name, FreshName.FromPrefix("name")).map(_ => result)
    }
    val defaultCase = MatchCase.typeMatch[String](FreshName.FromPrefix("other")).map(_ => default)
    NonEmptyVector.fromVector((matchCases :+ defaultCase).toVector) match {
      case Some(all) => MatchCase.matchOn[String, A](scrutinee)(all)
      // $COVERAGE-OFF$ the default case is always there
      case None => default
      // $COVERAGE-ON$
    }
  }

  /** `items.foldRight(error)((item, elseExpr) => f(item, elseExpr))` for a chain of `if (..) .. else <elseExpr>` built
    * one item at a time, which nests the tree once per item: here the chain is cut into pieces of `chunkSize` items,
    * each piece is a local `def` whose last `else` calls the next piece, so the tree is `chunkSize + n / chunkSize`
    * levels deep instead of `n`. Use it where a `match` cannot be (the cases are tested by something else than the
    * equality of a name).
    *
    * Everything is evaluated in order and only as far as needed, like in the original chain. The defs are local to the
    * returned expression (a block).
    */
  def foldElse[X, A: Type](items: List[X], error: Expr[A], chunkSize: Int = 16)(
      f: (X, Expr[A]) => Expr[A]
  ): Expr[A] =
    if (items.size <= chunkSize) items.foldRight(error)(f)
    else {
      val chunks = items.grouped(chunkSize).toList
      var cache = ValDefsCache.empty
      var next: Expr[A] = error
      chunks.zipWithIndex.reverse.foreach { case (chunk, index) =>
        val body = chunk.foldRight(next)(f)
        val key = s"chunk$index"
        cache = ValDefBuilder.ofDef0[A](FreshName.FromPrefix("dispatchChunk")).buildCachedWith(cache, key)(_ => body)
        next = cache.get0Ary[A](key).get
      }
      cache.toValDefs.use(_ => next)
    }

  /** The concatenation of the lists, as a balanced tree of `:::` (depth `log2(n)`) instead of the chain
    * `a ::: (b ::: (c ::: ...))` that a `foldRight` makes (depth `n`).
    */
  def balancedConcat[A: Type](parts: List[Expr[List[A]]]): Expr[List[A]] = {
    def balanced(parts: Vector[Expr[List[A]]]): Expr[List[A]] = parts.size match {
      case 0 => Expr.quote(List.empty[A])
      case 1 => parts.head
      case n =>
        val (left, right) = parts.splitAt(n / 2)
        Expr.quote(Expr.splice(balanced(left)) ::: Expr.splice(balanced(right)))
    }
    balanced(parts.toVector)
  }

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
