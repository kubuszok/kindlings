//> using scala 2.13.18
package usage

trait AlgWithExtraTP[F[_], T] { def a(i: Int): F[T] }
object Aliases { type AlgWithExtraTPString[F[_]] = AlgWithExtraTP[F, String] }
trait Plain[F[_]] { def a(i: Int): F[String] }

object Main {
  def main(args: Array[String]): Unit = {
    println(repro.Repro.stub[Plain])
    println(repro.Repro.stub[Aliases.AlgWithExtraTPString])
    println(repro.Repro.quoted[Plain])
    println(repro.Repro.quoted[Aliases.AlgWithExtraTPString])
  }
}
