package usage

/** Scala 2: `Method.totalParameters` of `a` has empty clauses (`List(List(), List())`) when a parameter's type is an
  * abstract type-constructor member (`this.TC[T]`); `b` (`Ordering[T]`) is listed correctly.
  */
object UsageTypeClassMember {
  trait AlgTC[F[_]] {
    type TC[T]
    def a[T: TC](t: T): F[String]
    def b[T: Ordering](t: T): F[String] // control: a class type constructor in the context bound
  }
  val src: AlgTC[Option] = new AlgTC[Option] {
    type TC[T] = Ordering[T]
    def a[T: TC](t: T): Option[String] = Some(t.toString)
    def b[T: Ordering](t: T): Option[String] = Some(t.toString)
  }
  val w = repro.Repro.wrap[AlgTC[Option]](src)
  type W[A] = Any
  val srcW: AlgTC[W] = new AlgTC[W] {
    type TC[T] = Ordering[T]
    def a[T: TC](t: T): W[String] = t.toString
    def b[T: Ordering](t: T): W[String] = t.toString
  }
  val w2 = repro.Repro.wrap[AlgTC[W]](srcW)
}
