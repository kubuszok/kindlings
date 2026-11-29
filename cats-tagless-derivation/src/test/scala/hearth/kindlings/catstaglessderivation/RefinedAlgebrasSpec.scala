package hearth.kindlings.catstaglessderivation

import cats.Show
import cats.arrow.FunctionK
import cats.data.Tuple2K
import cats.tagless.{ApplyK, ContravariantK, FunctorK, InvariantK, SemigroupalK}
import cats.tagless.aop.Instrument
import hearth.MacroSuite

import scala.util.Try

/** Algebras with type members (cats-tagless' `autoFunctorKTests` / `autoInvariantKTests` `AlgWithTypeMember`,
  * `AlgWithTypeBound`, `AlgWithAbstractTypeClass`, `AspectTests`): refined (`Alg.Aux[F, String]`: the type member is
  * fixed by the refinement and kept by the derived instance) and plain (`Alg[F]`: the abstract type member is taken
  * over from the source algebra, `type T = af.T`, like cats-tagless' `delegateAbstractTypes`).
  */
final class RefinedAlgebrasSpec extends MacroSuite {
  import UpstreamAlgebras.*

  private val fk: FunctionK[Try, Option] = new FunctionK[Try, Option] {
    def apply[A](fa: Try[A]): Option[A] = fa.toOption
  }
  private val gk: FunctionK[Option, Try] = new FunctionK[Option, Try] {
    def apply[A](fa: Option[A]): Try[A] = Try(fa.get)
  }

  /** Compiles only when `A` and `B` are the same type. */
  private def assertSameType[A, B](implicit ev: A =:= B): Unit = assert(ev != null)

  private val optionToList: FunctionK[Option, List] = new FunctionK[Option, List] {
    def apply[A](fa: Option[A]): List[A] = fa.toList
  }

  group("refined algebras (the refinement fixes the type member)") {

    test("FunctorK of AlgWithTypeMember.Aux[F, String] (autoFunctorKTests)") {
      val functorK: FunctorK[AlgWithTypeMemberString] = KindlingsFunctorK.derived[AlgWithTypeMemberString]
      val tryAlg: AlgWithTypeMember.Aux[Try, String] = new AlgWithTypeMember[Try] {
        type T = String
        def a(i: Int): Try[String] = Try(i.toString)
      }
      val optAlg = functorK.mapK(tryAlg)(fk)
      assertSameType[optAlg.T, String]
      val result: Option[String] = optAlg.a(5)
      result ==> Some("5")
    }

    test("FunctorK and InvariantK of AlgWithTypeBound.Aux[F, B.type] (autoFunctorKTests)") {
      import AlgWithTypeBound.*
      val tryAlg: AlgWithTypeBound.Aux[Try, B.type] = new AlgWithTypeBound[Try] {
        type T = B.type
        def t: Try[B.type] = Try(B)
      }
      val functorK: FunctorK[AlgWithTypeBoundB] = KindlingsFunctorK.derived[AlgWithTypeBoundB]
      val optAlg = functorK.mapK(tryAlg)(fk)
      assertSameType[optAlg.T, B.type]
      val result: Option[B.type] = optAlg.t
      result ==> Some(B)

      val invariantK: InvariantK[AlgWithTypeBoundB] = KindlingsInvariantK.derived[AlgWithTypeBoundB]
      val invAlg = invariantK.imapK(tryAlg)(fk)(gk)
      assertSameType[invAlg.T, B.type]
      invAlg.t ==> Some(B)
    }

    test("FunctorK of AlgWithAbstractTypeClass.Aux[F, Show] (a type-constructor member, autoFunctorKTests)") {
      val functorK: FunctorK[AlgWithAbstractTypeClassShow] = KindlingsFunctorK.derived[AlgWithAbstractTypeClassShow]
      val tryAlg: AlgWithAbstractTypeClass.Aux[Try, Show] = new AlgWithAbstractTypeClass[Try] {
        type TC[T] = Show[T]
        def a[T: TC](t: T): Try[String] = Try(Show[T].show(t))
      }
      val optAlg = functorK.mapK(tryAlg)(fk)
      assertSameType[optAlg.TC[Boolean], Show[Boolean]]
      val show: optAlg.TC[Boolean] = Show.show[Boolean](b => s"<$b>")
      optAlg.a(true) ==> Some("true")
      optAlg.a(true)(show) ==> Some("<true>")
    }

    test("InvariantK of InvAlgWithTypeMember.Aux[F, String] (autoInvariantKTests)") {
      val invariantK: InvariantK[InvAlgWithTypeMemberString] = KindlingsInvariantK.derived[InvAlgWithTypeMemberString]
      val tryAlg: InvAlgWithTypeMember.Aux[Try, String] = new InvAlgWithTypeMember[Try] {
        type T = String
        def a(i: Try[String]): Try[String] = i.map(_ + "a")
      }
      val optAlg = invariantK.imapK(tryAlg)(fk)(gk)
      assertSameType[optAlg.T, String]
      optAlg.a(Some("4")) ==> Some("4a")
    }

    test("ContravariantK of ContraAlgWithTypeMember.Aux[F, Int]") {
      val contravariantK: ContravariantK[ContraAlgWithTypeMemberInt] =
        KindlingsContravariantK.derived[ContraAlgWithTypeMemberInt]
      val tryAlg: ContraAlgWithTypeMember.Aux[Try, Int] = new ContraAlgWithTypeMember[Try] {
        type T = Int
        def size(i: Try[Int]): Int = i.getOrElse(-1)
      }
      val optAlg = contravariantK.contramapK(tryAlg)(gk)
      assertSameType[optAlg.T, Int]
      optAlg.size(Some(3)) ==> 3
    }

    test("SemigroupalK and ApplyK of AlgWithTypeMember.Aux[F, String]") {
      def alg(suffix: String): AlgWithTypeMember.Aux[Option, String] = new AlgWithTypeMember[Option] {
        type T = String
        def a(i: Int): Option[String] = Some(s"$i$suffix")
      }
      val semigroupalK: SemigroupalK[AlgWithTypeMemberString] = KindlingsSemigroupalK.derived[AlgWithTypeMemberString]
      val p = semigroupalK.productK(alg("a"), alg("b"))
      assertSameType[p.T, String]
      p.a(1) ==> Tuple2K[Option, Option, String](Some("1a"), Some("1b"))

      val applyK: ApplyK[AlgWithTypeMemberString] = KindlingsApplyK.derived[AlgWithTypeMemberString]
      applyK.productK(alg("a"), alg("b")).a(2) ==> Tuple2K[Option, Option, String](Some("2a"), Some("2b"))
      val mapped = applyK.mapK(alg("c"))(optionToList)
      assertSameType[mapped.T, String]
      mapped.a(3) ==> List("3c")
    }

    test("Instrument of AlgWithTypeMember.Aux[F, Unit] (AspectTests)") {
      val instrument: Instrument[AlgWithTypeMemberUnit] = KindlingsInstrument.derived[AlgWithTypeMemberUnit]
      val inst = instrument.instrument(new AlgWithTypeMember[Option] {
        type T = Unit
        def a(i: Int): Option[Unit] = Some(())
      })
      assertSameType[inst.T, Unit]
      inst.a(42).algebraName ==> "AlgWithTypeMember"
      inst.a(42).methodName ==> "a"
      inst.a(42).value ==> Some(())
    }
  }

  group("plain algebras with abstract type members (taken over from the source algebra)") {

    test("FunctorK of AlgWithTypeBound (autoFunctorKTests: derives FunctorK)") {
      import AlgWithTypeBound.*
      val functorK: FunctorK[AlgWithTypeBound] = KindlingsFunctorK.derived[AlgWithTypeBound]
      val tryAlg = new AlgWithTypeBound[Try] {
        type T = B.type
        def t: Try[B.type] = Try(B)
      }
      val result: Option[A] = functorK.mapK(tryAlg)(fk).t
      result ==> Some(B)
    }

    test("FunctorK of AlgWithTypeMember") {
      val functorK: FunctorK[AlgWithTypeMember] = KindlingsFunctorK.derived[AlgWithTypeMember]
      val tryAlg = new AlgWithTypeMember[Try] {
        type T = String
        def a(i: Int): Try[String] = Try(i.toString)
      }
      (functorK.mapK(tryAlg)(fk).a(5): Option[Any]) ==> Some("5")
    }

    test("InvariantK of InvAlgWithTypeMember") {
      val invariantK: InvariantK[InvAlgWithTypeMember] = KindlingsInvariantK.derived[InvAlgWithTypeMember]
      val tryAlg: InvAlgWithTypeMember[Try] = new InvAlgWithTypeMember[Try] {
        type T = String
        def a(i: Try[String]): Try[String] = i.map(_ + "a")
      }
      val optAlg = invariantK.imapK(tryAlg)(fk)(gk)
      // The derived instance's `T` is the source's `T`, abstract outside of it.
      (optAlg.a(Some("4").asInstanceOf[Option[optAlg.T]]): Option[Any]) ==> Some("4a")
    }

    test("ContravariantK of ContraAlgWithTypeMember") {
      val contravariantK: ContravariantK[ContraAlgWithTypeMember] =
        KindlingsContravariantK.derived[ContraAlgWithTypeMember]
      val tryAlg = new ContraAlgWithTypeMember[Try] {
        type T = Int
        def size(i: Try[Int]): Int = i.getOrElse(-1)
      }
      val optAlg = contravariantK.contramapK(tryAlg)(gk)
      optAlg.size(Some(7).asInstanceOf[Option[optAlg.T]]) ==> 7
    }

    test("FunctorK of AlgWithAbstractTypeClass (autoFunctorKTests: alg with abstract type class)") {
      val functorK: FunctorK[AlgWithAbstractTypeClass] = KindlingsFunctorK.derived[AlgWithAbstractTypeClass]
      val tryAlg = new AlgWithAbstractTypeClass[Try] {
        type TC[T] = Show[T]
        def a[T: TC](t: T): Try[String] = Try(Show[T].show(t))
      }
      val optAlg = functorK.mapK(tryAlg)(fk)
      optAlg.a(true)(Show[Boolean].asInstanceOf[optAlg.TC[Boolean]]) ==> Some("true")
    }
  }
}
