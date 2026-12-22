package printer

import scala.annotation.publicInBinary

import Printer.always

/** Prints a value of type `A` into a `StringBuilder`. */
abstract class Printer[A] private[printer] () {

  /** Returns the builder on success. On failure returns the error and leaves the builder as it was. */
  def print(a: A, out: StringBuilder): Either[PrintingError, StringBuilder] = {
    val length = out.length
    run(a, out) match {
      case failure: Failure =>
        val error = PrintingError(failure.expected, failure.found)
        out.setLength(length)
        Left(error)
      case out: StringBuilder => Right(out)
    }
  }

  /** Returns the builder to continue with. It is up to the caller to discard what is printed before a failure. */
  private[printer] def run(a: A, out: StringBuilder): StringBuilder | Failure

  /** Prints the first `n` elements of `a` as a tuple. */
  private[printer] def runFirst(a: Product, n: Int, out: StringBuilder): StringBuilder | Failure =
    run(Tuple.fromArray(Array.tabulate(n)(a.productElement)).asInstanceOf[A], out)

  /** Adapts this printer to type `B` by converting with `f`; fails if `f` returns Left. */
  def contraMap[B](f: B => Either[Throwable, A]): Printer[B] = { (b, out) =>
    f(b) match {
      case Right(a) => run(a, out)
      case Left(e)  => Failure(e.getMessage, out)
    }
  }

  /** Like `contraMap` but with a total function (no failure from conversion). */
  def contraMapSuccess[B](f: B => A): Printer[B] = (b, out) => run(f(b), out)

  /** Prints a pair: runs this on the first element, then `that` on the second into the same builder. */
  def zip[B](that: Printer[B]): Printer[(A, B)] = Zip(this, that)

  /** Same as `zip(that)` but only the value is passed; the unit printer gets `()`. */
  def skip(that: Printer[Unit]): Printer[A] = Skip(this, that)

  /** If `that` is defined, same as `skip(that)`; otherwise this printer unchanged. */
  def skipOpt(that: Option[Printer[Unit]]): Printer[A] = that.fold(this)(skip)

  /** Tries this printer; if it fails, discards its output and tries `that`. */
  def or(that: => Printer[A]): Printer[A] = Or(this, () => that)

  /** Prints each element with optional separator between and terminator after. */
  def zeroOrMore(
      separator: Printer[Unit] = always(),
      terminator: Printer[Unit] = always()
  ): Printer[List[A]] = ZeroOrMore(this, separator, terminator)

  /** Prints the same value `times` in a row. */
  def repeat(times: Int): Printer[A] = Repeat(this, times)
}

object Printer {

  /** Creates a printer from a function, which appends the value to the builder and returns it. */
  def apply[A](print: (A, StringBuilder) => Either[PrintingError, StringBuilder]): Printer[A] = Custom(print)

  /** Appends the integer to the builder. */
  val int: Printer[Int] = (int, out) => out.append(int)

  /** Appends the double as a decimal number, that is without an exponent. */
  val double: Printer[Double] = { (double, out) =>
    val abs = math.abs(double)
    if (abs == 0 || abs >= 1e-3 && abs < 1e7 || !double.isFinite) out.append(double)
    else out.append(java.math.BigDecimal.valueOf(double).stripTrailingZeros.toPlainString)
  }

  /** Appends the character to the builder. */
  val char: Printer[Char] = (char, out) => out.append(char)

  /** Appends a single space. */
  val whitespace: Printer[Unit] = (_, out) => out.append(' ')

  /** Appends a newline. */
  val newline: Printer[Unit] = (_, out) => out.append('\n')

  /** Always fails with the given expected message. */
  def never[A](expected: String = "fail"): Printer[A] = (a, _) => Failure(expected, a)

  /** Succeeds without appending anything. */
  def always[A](): Printer[A] = (_, out) => out

  /** Appends the fixed string `p`. */
  def prefix(p: String): Printer[Unit] = (_, out) => out.append(p)

  /** Prints the value only if it starts with `lit` (appends `lit`). */
  def literal(lit: String): Printer[String] = (s, out) => if (s.startsWith(lit)) out.append(lit) else Failure(lit, s)

  /** Appends the value only if every character satisfies `p`. */
  inline def prefix(p: Char => Boolean): Printer[String] = prefixIf { s =>
    // Inlined to get a loop per predicate, as the JVM only optimizes calls of the same few functions
    var i = 0
    while (i < s.length && p(s.charAt(i))) i += 1
    i == s.length
  }

  @publicInBinary private[printer] def prefixIf(matches: String => Boolean): Printer[String] =
    (s, out) => if (matches(s)) out.append(s) else Failure(s"$s to match the prefix", s)

  /** Tries each printer in order; succeeds with the first success. */
  def oneOf[A](ps: Printer[A]*): Printer[A] = {
    val printers = ps.toArray
    printers.length match {
      case 0 => never("one printer")
      case 1 => printers.head
      case _ => OneOf(printers)
    }
  }

  def oneOf[A](ps: List[Printer[A]]): Printer[A] = oneOf(ps*)
}
