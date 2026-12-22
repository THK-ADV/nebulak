package parser

import scala.annotation.publicInBinary

/** Parses a prefix of a string into a value of type `A`, returning the result and the remaining string. */
abstract class Parser[A] private[parser] () {
  import Parser.always
  import Parser.never

  /** Returns either the value and the rest behind it or the error and the whole input. */
  def parse(input: String): (Either[ParsingError, A], String) = {
    val in = Cursor(input)
    val a  = run(in)
    if (a.failed) (Left(in.error), input) else (Right(a.value), in.rest)
  }

  /** Parses at the position of `in` and moves it behind the value. It is up to the caller to go back after a failure. */
  private[parser] def run(in: Cursor): A | Failed.type

  /** Parses a tuple like `run`, but stores its elements in `values`. Returns whether it succeeds. */
  private[parser] def runInto(in: Cursor, values: Array[Any]): Boolean = {
    val a = run(in)
    !a.failed && {
      val tuple = a.asInstanceOf[Product]
      var i     = 0
      while (i < tuple.productArity) {
        values(i) = tuple.productElement(i)
        i += 1
      }
      true
    }
  }

  /** What every accepted input starts with and what is reported as expected otherwise, or null if there is no such string. */
  private[parser] def literal: String = null

  /** Transforms the result on success; leaves input and error unchanged on failure. */
  def map[B](f: A => B): Parser[B] = Mapped(this, f)

  /** Runs this parser, then the parser returned by `f` on the rest; fails if either fails. */
  def flatMap[B](f: A => Parser[B]): Parser[B] = FlatMapped(this, f)

  /** Tries this parser; if it fails, tries `that` on the same input. */
  def or[B >: A](that: => Parser[B]): Parser[B] = Or(this.asInstanceOf[Parser[B]], () => that)

  /** Runs this then `that` on the rest; succeeds with the pair of results. */
  def zip[B](that: Parser[B]): Parser[(A, B)] = Zip(this, that)

  /** Same as `zip(that)` but keeps only this parser's result. */
  def skip[B](that: Parser[B]): Parser[A] = Skip(this, that)

  /**
   * Repeatedly parses this (with optional separator/terminator) into a list; enforces `minimum` elements. Consumes a
   * trailing separator and stops if neither the separator nor this consumes input.
   */
  def many(
      separator: Parser[Unit] = always(()),
      terminator: Parser[Unit] = always(()),
      minimum: Int = 0
  ): Parser[List[A]] =
    if (minimum < 0) never("minimum to be positive") else Many(this, separator, terminator, minimum)

  /**
   * Parses this until the input is empty; separator between elements. Fails if an element or separator fails, or if
   * neither of them consumes input.
   */
  def all(separator: Parser[Unit] = always(())): Parser[List[A]] = All(this, separator)

  /** Wraps the result in `Some` on success, or returns `None` without consuming input on failure. */
  def option: Parser[Option[A]] = Optional(this)
}

object Parser {

  /**
   * Creates a parser from a function, which gets the remaining input and returns the result and the rest. Prefer to
   * combine existing parsers, as the remaining input has to be copied.
   */
  def apply[A](parse: String => (Either[ParsingError, A], String)): Parser[A] = Custom(parse)

  /** Succeeds immediately with `a`, consuming no input. */
  def always[A](a: A): Parser[A] = _ => a

  /** Always fails with the given expected message; consumes no input. */
  def never[A](expected: String = "fail"): Parser[A] = _.fail(expected)

  /** Parses a single character. */
  val char: Parser[Char] = in =>
    if (in.isEmpty) in.fail("a char")
    else {
      in.position += 1
      in.input.charAt(in.position - 1)
    }

  /** Parses optional '+' or '-' and returns 1 or -1. */
  val sign: Parser[Int] = oneOf(Literal("+", 1), Literal("-", -1))

  /** Parses an optional sign followed by digits into an integer. */
  val int: Parser[Int] = { in =>
    val input = in.input
    val start = signEnd(in)
    var i     = start
    var n     = 0L
    var digit = digitAt(input, i)
    while (digit >= 0 && n <= Int.MaxValue) {
      n = n * 10 + digit
      i += 1
      digit = digitAt(input, i)
    }
    if (isNegative(in)) n = -n
    if (i == start || digit >= 0 || n != n.toInt) in.fail("an integer")
    else {
      in.position = i
      n.toInt
    }
  }

  private def digitAt(input: String, i: Int) = if (i < input.length) Character.digit(input.charAt(i), 10) else -1

  private def isNegative(in: Cursor) = !in.isEmpty && in.input.charAt(in.position) == '-'

  /** The position behind an optional sign. */
  private def signEnd(in: Cursor) =
    if (isNegative(in) || !in.isEmpty && in.input.charAt(in.position) == '+') in.position + 1 else in.position

  /** Parses an optional sign followed by a decimal number. */
  val double: Parser[Double] = { in =>
    val input    = in.input
    val start    = signEnd(in)
    var end      = start
    var n        = 0L
    var digits   = 0
    var decimals = -1
    var continue = true
    while (continue && end < input.length) {
      val c = input.charAt(end)
      if (c >= '0' && c <= '9') {
        n = n * 10 + (c - '0')
        digits += 1
        if (decimals >= 0) decimals += 1
        end += 1
      } else if (c == '.' && decimals == -1) {
        decimals = 0
        end += 1
      } else continue = false
    }
    if (digits == 0 || end < input.length && input.charAt(end).isDigit) in.fail("a double")
    else {
      // Both operands are exact if there are up to 15 digits, so that the quotient is rounded correctly
      val d =
        if (digits <= 15) n / powersOf10(math.max(decimals, 0))
        else java.lang.Double.parseDouble(input.substring(start, end))
      val negative = isNegative(in)
      in.position = end
      if (negative) -d else d
    }
  }

  private val powersOf10 = Array.iterate(1d, 16)(_ * 10)

  /** Parses "true" or "false". */
  val boolean: Parser[Boolean] = oneOf(Literal("true", true), Literal("false", false))

  /** Parses a single whitespace character. */
  val whitespace: Parser[Unit] = in =>
    if (in.isEmpty || !in.input.charAt(in.position).isWhitespace) in.fail("whitespace")
    else in.position += 1

  /** Consumes zero or more whitespace characters; always succeeds. */
  val zeroOrMoreSpaces: Parser[Unit] = in =>
    while (!in.isEmpty && in.input.charAt(in.position).isWhitespace) in.position += 1

  /** Parses a newline (\\n or \\r\\n). */
  val newline: Parser[Unit] = in =>
    if (in.input.startsWith("\n", in.position)) in.position += 1
    else if (in.input.startsWith("\r\n", in.position)) in.position += 2
    else in.fail("newline")

  /** Succeeds only when the input is empty. */
  val end: Parser[Unit] = in => if (in.isEmpty) () else in.fail("end of input")

  /** Consumes and returns the entire remaining input. */
  val rest: Parser[String] = in => in.take(in.input.length, in.input.length)

  /** Succeeds if the input starts with `p`, consuming it. */
  def prefix(p: String): Parser[Unit] = Literal(p, ())

  /** Like `prefix(lit)` but returns the matched string. */
  def literal(lit: String): Parser[String] = Literal(lit, lit)

  /** Parses the longest prefix of characters satisfying `p` and returns it. */
  inline def prefix(p: Char => Boolean): Parser[String] = scan { (input, start) =>
    // Inlined to get a loop per predicate, as the JVM only optimizes calls of the same few functions
    var end = start
    while (end < input.length && p(input.charAt(end))) end += 1
    end
  }

  /** Parses the non-empty string up to the position returned by `end`. */
  @publicInBinary private[parser] def scan(end: Scan): Parser[String] = { in =>
    val next = end(in.input, in.position)
    if (next == in.position) in.fail("a given prefix") else in.take(next, next)
  }

  private[parser] trait Scan {
    def apply(input: String, start: Int): Int
  }

  /** Parses and returns the substring before the first `string`; consumes the delimiter. */
  def prefixTo(string: String): Parser[String] = { in =>
    val end = in.indexOf(string, in.position)
    if (end == -1) in.fail(string) else in.take(end, end + string.length)
  }

  /** Parses and returns the substring before the first `string`; leaves the delimiter in the rest. */
  def prefixUntil(string: String): Parser[String] = { in =>
    val end = in.indexOf(string, in.position)
    if (end == -1) in.fail(string) else in.take(end, end)
  }

  /** Tries each parser in order; succeeds with the first success. */
  def oneOf[A](ps: Parser[A]*): Parser[A] = {
    val parsers = ps.toArray
    parsers.length match {
      case 0 => never("one parser")
      case 1 => parsers.head
      case _ => OneOf(parsers)
    }
  }

  def oneOf[A](ps: List[Parser[A]]): Parser[A] = oneOf(ps*)

  /** Runs `p` and discards its result (success with `()`). */
  def skipFirst[A](p: Parser[A]): Parser[Unit] = p.map(_ => ())

  /** Runs `p` or succeeds with `()` without consuming input. */
  def optional[A >: Unit](p: Parser[A]): Parser[A] = p.or(always(()))

  /** Succeeds when `p` fails; fails when `p` succeeds; consumes no input. */
  def not[A >: Unit](p: Parser[A]): Parser[A] = { in =>
    val input    = in.input
    val position = in.position
    val a        = p.run(in)
    in.moveTo(input, position)
    if (a.failed) () else in.fail("not to succeed")
  }

  /** Parses `from` and everything up to (but not including) the first `to` behind it. */
  def range(from: String, to: String): Parser[String] = { in =>
    if (!in.input.startsWith(from, in.position)) in.fail(s"string to start with $from as a lower bound")
    else {
      val end = in.indexOf(to, in.position + from.length)
      if (end == -1) in.fail(s"string to contain $to as a upper bound") else in.take(end, end)
    }
  }
}
