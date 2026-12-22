package parser

import org.scalatest.Assertion
import org.scalatest.Assertions

trait ParserAssertions { self: Assertions =>

  /** Asserts that `p` parses `value` and leaves `rest`. */
  def succeeds[A](p: Parser[A], input: String)(value: A, rest: String): Assertion =
    assert(p.parse(input) == (Right(value), rest))

  /** Asserts that `p` fails with the given error and leaves the whole input as rest. */
  def fails[A](p: Parser[A], input: String)(expected: String, found: String): Assertion =
    assert(p.parse(input) == (Left(ParsingError(expected, found)), input))
}
