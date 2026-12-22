package printer

import org.scalatest.Assertion
import org.scalatest.Assertions

trait PrinterAssertions { self: Assertions =>

  /** Asserts that `p` appends `output` to what is already printed. */
  def prints[A](p: Printer[A], a: A)(output: String): Assertion =
    assert(p.print(a, new StringBuilder("> ")).map(_.toString) == Right(s"> $output"))

  /** Asserts that `p` fails with the given error. */
  def fails[A](p: Printer[A], a: A)(expected: String, found: String): Assertion =
    assert(p.print(a, new StringBuilder("> ")) == Left(PrintingError(expected, found)))
}
