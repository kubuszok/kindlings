//> using scala 2.13.18
//> using options -Xsource:3
package usage

object Usage {
  type W[A] = Any // an alias type constructor (Kindlings' erased `WCtor1`/`WCtor2`)

  trait Alg[F[_]] {
    type T
    def a: F[T]
  }

  val optionAlg: Alg[Option] = new Alg[Option] { type T = String; def a: Option[String] = Some("a") }
  val wAlg: Alg[W] = new Alg[W] { type T = String; def a: W[String] = "a" }
  val wRefined: Alg[W] { type T = String } = new Alg[W] { type T = String; def a: W[String] = "a" }

  // compiles: a class type constructor
  val ok = repro.Repro.wrap[Alg[Option]](optionAlg)
  // fails: `override def a: scala.Any[this.T]` - "Any does not take type parameters"
  val plain = repro.Repro.wrap[Alg[W]](wAlg)
  // fails the same way with the type member fixed by a refinement
  val refined = repro.Repro.wrap[Alg[W] { type T = String }](wRefined)
}
