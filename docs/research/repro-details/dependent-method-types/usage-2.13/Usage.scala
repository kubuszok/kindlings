//> using scala 2.13.18
//> using options -Xsource:3
package usage

trait DepFn[A] { type Out }
trait AlgWithDependentType {
  def dependent[A](f: DepFn[A])(out: f.Out): List[A => f.Out]
}

object Main {
  val src: AlgWithDependentType = new AlgWithDependentType {
    def dependent[A](f: DepFn[A])(out: f.Out): List[A => f.Out] = List((_: A) => out)
  }
  def main(args: Array[String]): Unit = {
    val a = repro.Repro.forward[AlgWithDependentType](src)
    val b = repro.Repro.forwardCasting[AlgWithDependentType](src)
    val fn = new DepFn[Int] { type Out = String }
    println(a.dependent(fn)("x").map(_(1)))
    println(b.dependent(fn)("x").map(_(1)))
  }
}
