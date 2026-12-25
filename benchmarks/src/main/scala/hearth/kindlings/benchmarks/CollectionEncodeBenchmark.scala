package hearth.kindlings.benchmarks

import hearth.kindlings.circederivation.KindlingsEncoder
import hearth.kindlings.pureconfigderivation.KindlingsConfigWriter
import hearth.kindlings.sconfigderivation.ConfigCodec
import hearth.kindlings.ubjsonderivation.{UBJsonValueCodec, UBJsonWriter}
import hearth.kindlings.xmlderivation.{KindlingsXmlEncoder, XmlEncoder}
import hearth.kindlings.yamlderivation.KindlingsYamlEncoder
import io.circe.{Encoder, Json}
import org.openjdk.jmh.annotations.*
import org.virtuslab.yaml.{Node, YamlEncoder}
import pureconfig.ConfigWriter

import java.util.concurrent.TimeUnit

/** A class whose encoding is dominated by its collections: the per-element cost of the generated collection encoders.
  */
case class Collections(addresses: List[Address], numbers: Vector[Int], names: List[String])

object Collections {
  val value: Collections = Collections(
    addresses = List.tabulate(50)(i => Address(s"$i Main St", "Springfield", "62704", "US")),
    numbers = Vector.tabulate(200)(identity),
    names = List.tabulate(100)(i => s"name$i")
  )
}

object KindlingsCollectionEncoders {
  val circe: Encoder[Collections] = KindlingsEncoder.derived[Collections]
  val yaml: YamlEncoder[Collections] = KindlingsYamlEncoder.derived[Collections]
  val sconfig: ConfigCodec[Collections] = ConfigCodec.derived[Collections]
  val pureconfig: ConfigWriter[Collections] = KindlingsConfigWriter.derived[Collections]
  val ubjson: UBJsonValueCodec[Collections] = UBJsonValueCodec.derived[Collections]
  val xml: XmlEncoder[Collections] = KindlingsXmlEncoder.derived[Collections]
}

@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.Throughput))
@OutputTimeUnit(TimeUnit.SECONDS)
@Warmup(iterations = 5, time = 1)
@Measurement(iterations = 10, time = 1)
@Fork(2)
class CollectionEncodeBenchmark {

  @Benchmark def circe(): Json = KindlingsCollectionEncoders.circe(Collections.value)

  @Benchmark def yaml(): Node = KindlingsCollectionEncoders.yaml.asNode(Collections.value)

  @Benchmark def sconfig(): org.ekrich.config.ConfigValue = KindlingsCollectionEncoders.sconfig.to(Collections.value)

  @Benchmark def pureconfig(): com.typesafe.config.ConfigValue =
    KindlingsCollectionEncoders.pureconfig.to(Collections.value)

  @Benchmark def ubjson(): Array[Byte] = {
    val writer = new UBJsonWriter()
    KindlingsCollectionEncoders.ubjson.encode(writer, Collections.value)
    writer.toByteArray
  }

  @Benchmark def xml(): scala.xml.Elem = KindlingsCollectionEncoders.xml.encode(Collections.value, "collections")
}
