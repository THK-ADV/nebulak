package bench

import java.util.concurrent.TimeUnit

import example.ModuleDescription
import org.openjdk.jmh.annotations._
import printer.Printer._

@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@Fork(1)
@Warmup(iterations = 5, time = 1)
@Measurement(iterations = 5, time = 1)
class PrinterBenchmark {

  private val module = ModuleDescription.printer
  private val ints   = int.zeroOrMore(prefix(","))

  @Benchmark
  def printModule(): Any = module.print(Fixture.module, new StringBuilder)

  @Benchmark
  def printInts(): Any = ints.print(Fixture.ints, new StringBuilder)
}
