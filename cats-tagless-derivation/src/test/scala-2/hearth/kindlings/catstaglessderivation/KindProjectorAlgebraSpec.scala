package hearth.kindlings.catstaglessderivation

import cats.arrow.FunctionK
import cats.tagless.FunctorK
import hearth.MacroSuite

import scala.util.Try

/** cats-tagless' "Alg with extra type parameters", the Scala 2 forms: kind-projector's type lambda (Scala 2 syntax, so
  * this spec is Scala 2 only) and the type lambda scalac infers from the expected type.
  */
final class KindProjectorAlgebraSpec extends MacroSuite {
  import UpstreamAlgebras.*

  private val fk: FunctionK[Try, Option] = new FunctionK[Try, Option] {
    def apply[A](fa: Try[A]): Option[A] = fa.toOption
  }

  test("a kind-projector lambda as the explicit type argument (AlgWithExtraTP[*[_], String])") {
    // scalafmt's Scala 3 syntax rewrite turns `*[_]` into `*[?]`, which kind-projector does not read as a type lambda.
    // format: off
    val functorK = KindlingsFunctorK.derived[AlgWithExtraTP[*[_], String]]
    // format: on
    val tryAlg = new AlgWithExtraTP[Try, String] { def a(i: Int) = Try(i.toString) }
    functorK.mapK(tryAlg)(fk).a(12) ==> Some("12")
  }

  test("the type lambda inferred from the expected type (FunctorK[AlgWithExtraTPString])") {
    val functorK: FunctorK[AlgWithExtraTPString] = KindlingsFunctorK.derived
    val tryAlg: AlgWithExtraTPString[Try] = new AlgWithExtraTP[Try, String] { def a(i: Int) = Try(i.toString) }
    functorK.mapK(tryAlg)(fk).a(12) ==> Some("12")
  }
}
