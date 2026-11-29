package hearth.kindlings.di

/** A case class with a non-public constructor and a user-written `apply`: the user `apply` is the single usable
  * companion `apply` (the generated one has the constructor's access, so it is not a candidate where the constructor is
  * not).
  *
  * Scala 3 only: on Scala 2.13 the generated `apply` of such a case class is public unless the build enables
  * `-Xsource-features:case-apply-copy-access`, so there are two matching `apply`s and `wire` reports them as ambiguous.
  */
object CaseClassCompanionApplySpec {

  final class CA()

  object PrivateCtor {
    final case class Target private (a: CA, label: String)
    object Target {
      def apply(a: CA): Target = new Target(a, "from apply")
    }
  }

  object PackagePrivateCtor {
    final case class Target private[PackagePrivateCtor] (a: CA, label: String)
    object Target {
      def apply(a: CA): Target = new Target(a, "from apply")
    }
  }

  object Module {
    lazy val a: CA = new CA
    lazy val priv: PrivateCtor.Target = DI.wire[PrivateCtor.Target]
  }
}

final class CaseClassCompanionApplySpec extends hearth.MacroSuite {
  import CaseClassCompanionApplySpec.*

  test("wires a case class with a private constructor through its user-written companion apply") {
    assert(Module.priv.a eq Module.a)
    assert(Module.priv.label == "from apply")
  }

  test("wires a case class with a private[pkg] constructor from outside that scope through its companion apply") {
    val a = new CA
    def build(a: CA): PackagePrivateCtor.Target = DI.wire[PackagePrivateCtor.Target]
    val t = build(a)
    assert(t.a eq a)
  }
}
