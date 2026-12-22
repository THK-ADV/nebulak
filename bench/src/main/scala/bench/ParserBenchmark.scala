package bench

import java.util.concurrent.TimeUnit

import example.ModuleDescription
import org.openjdk.jmh.annotations._
import parser.Parser
import parser.Parser._

@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@Fork(1)
@Warmup(iterations = 5, time = 1)
@Measurement(iterations = 5, time = 1)
class ParserBenchmark {

  private val module     = ModuleDescription.parser(Fixture.people)
  private val moduleText = Fixture.text
  private val ints       = int.many(prefix(","))
  private val intsText   = Fixture.ints.mkString(",")

  @Benchmark
  def parseModule(): Any = module.parse(moduleText)

  @Benchmark
  def buildParserAndParseModule(): Any = ModuleDescription.parser(Fixture.people).parse(moduleText)

  @Benchmark
  def parseInts(): Any = ints.parse(intsText)
}
