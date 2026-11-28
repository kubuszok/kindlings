package hearth.kindlings.catstaglessderivation

import cats.arrow.FunctionK
import cats.tagless.FunctorK
import hearth.MacroSuite

import scala.util.Try

/** cats-tagless' `autoFunctorKTests` "Alg with extra type parameters" on Scala 2: through a named alias passed as the
  * explicit type argument. (Scala 2 infers a type lambda from the expected type alone, and a type lambda applied inside a
  * cross-quote is not supported - see `KnownGapsSpec`; the Scala 3 forms are in `ExtraTypeParamsSpec`.)
  */
final class ExtraTypeParamsScala2Spec extends MacroSuite {
  import UpstreamAlgebras._

  private val fk: FunctionK[Try, Option] = new FunctionK[Try, Option] {
    def apply[A](fa: Try[A]): Option[A] = fa.toOption
  }

  test("Alg with extra type parameters through a named alias (AlgWithExtraTPString)") {
    val functorK: FunctorK[AlgWithExtraTPString] = KindlingsFunctorK.derived[AlgWithExtraTPString]
    val tryAlg: AlgWithExtraTPString[Try] = new AlgWithExtraTP[Try, String] { def a(i: Int) = Try(i.toString) }
    functorK.mapK(tryAlg)(fk).a(12) ==> Some("12")
  }
}
