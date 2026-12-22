package printer

/** The reason why a value could not be printed, which is rendered on demand. */
private[printer] final class Failure(_expected: => String, _found: => Any) {
  def expected: String = _expected
  def found: String    = String.valueOf(_found)
}

private[printer] final class Custom[A](f: (A, StringBuilder) => Either[PrintingError, StringBuilder])
    extends Printer[A] {

  def run(a: A, out: StringBuilder) = f(a, out) match {
    case Right(out) => out
    case Left(e)    => Failure(e.expected, e.found)
  }
}

private[printer] final class Constant[A >: Unit, B](p: Printer[A], f: A => B) extends Printer[B] {
  def run(b: B, out: StringBuilder) = {
    val b0 = f(())
    if (b0 == b) p.run((), out) else Failure(String.valueOf(b0), b)
  }
}

private[printer] final class Or[A](p: Printer[A], that: () => Printer[A]) extends Printer[A] {

  /** Evaluated on demand to support recursive printers. */
  private lazy val q = that()

  def run(a: A, out: StringBuilder) = {
    val length = out.length
    p.run(a, out) match {
      case e1: Failure =>
        out.setLength(length)
        q.run(a, out) match {
          case e2: Failure => Failure(s"${e1.expected} or ${e2.expected}", a)
          case out         => out
        }
      case out => out
    }
  }
}

private[printer] final class OneOf[A](ps: Array[Printer[A]]) extends Printer[A] {
  def run(a: A, out: StringBuilder): StringBuilder | Failure = {
    val length   = out.length
    val failures = new Array[Failure](ps.length)
    var i        = 0
    while (i < ps.length) {
      ps(i).run(a, out) match {
        case failure: Failure =>
          failures(i) = failure
          out.setLength(length)
        case out => return out
      }
      i += 1
    }
    Failure(failures.map(_.expected).mkString(" or "), a)
  }
}

private[printer] final class ZeroOrMore[A](p: Printer[A], separator: Printer[Unit], terminator: Printer[Unit])
    extends Printer[List[A]] {

  def run(as: List[A], start: StringBuilder): StringBuilder | Failure = {
    var out  = start
    var rest = as
    while (rest.nonEmpty) {
      if (rest ne as) separator.run((), out) match {
        case failure: Failure    => return failure
        case out0: StringBuilder => out = out0
      }
      p.run(rest.head, out) match {
        case failure: Failure    => return failure
        case out0: StringBuilder => out = out0
      }
      rest = rest.tail
    }
    val length = out.length
    terminator.run((), out) match {
      case failure: Failure =>
        out.setLength(length)
        Failure(s"terminator: ${failure.expected}", out)
      case out => out
    }
  }
}

private[printer] final class Repeat[A](p: Printer[A], times: Int) extends Printer[A] {
  def run(a: A, start: StringBuilder): StringBuilder | Failure = {
    var out = start
    var i   = 0
    while (i < times) {
      p.run(a, out) match {
        case failure: Failure    => return failure
        case out0: StringBuilder => out = out0
      }
      i += 1
    }
    out
  }
}

/**
 * Prints the value with `p` and then `()` with `q`.
 *
 * @param depth
 *   how deep the calls of `run` are nested, because `p` is one of these printers as well
 */
private[printer] final class Skip[A](private val p: Printer[A], private val q: Printer[Unit], private val depth: Int)
    extends Printer[A] {

  def run(a: A, out: StringBuilder) = p.run(a, out) match {
    case failure: Failure   => failure
    case out: StringBuilder => q.run((), out)
  }

  override def runFirst(a: Product, n: Int, out: StringBuilder) = p.runFirst(a, n, out) match {
    case failure: Failure   => failure
    case out: StringBuilder => q.run((), out)
  }
}

private[printer] object Skip {
  inline private val MaxDepth = 500

  /** Starts a new chain within the last printer if `p` is nested too deep, so that long chains don't exceed the stack. */
  def apply[A](p: Printer[A], q: Printer[Unit]): Printer[A] = p match {
    case p: Skip[A] if p.depth < MaxDepth => new Skip(p, q, p.depth + 1)
    case p: Skip[A]                       =>
      p.q match {
        case last: Skip[Unit] if last.depth >= MaxDepth => new Skip(p, q, p.depth + 1)
        case last                                       => new Skip(p.p, Skip(last, q), p.depth)
      }
    case _ => new Skip(p, q, 1)
  }
}

/** Prints `()` with `p` and then the value with `q`. */
private[printer] final class Take0[A >: Unit, B](p: Printer[A], q: Printer[B]) extends Printer[B] {
  def run(b: B, out: StringBuilder) = p.run((), out) match {
    case failure: Failure   => failure
    case out: StringBuilder => q.run(b, out)
  }
}

private[printer] final class Zip[A, B](p: Printer[A], q: Printer[B]) extends Printer[(A, B)] {
  def run(ab: (A, B), out: StringBuilder) = p.run(ab._1, out) match {
    case failure: Failure   => failure
    case out: StringBuilder => q.run(ab._2, out)
  }

  override def runFirst(a: Product, n: Int, out: StringBuilder) =
    p.run(a.productElement(0).asInstanceOf[A], out) match {
      case failure: Failure   => failure
      case out: StringBuilder => q.run(a.productElement(1).asInstanceOf[B], out)
    }
}

/** Prints the last element of a tuple with `q` and the ones before with `p`. */
private[printer] final class Take[A](p: Printer[?], last: Int, q: Printer[?]) extends Printer[A] {
  def run(a: A, out: StringBuilder) = runFirst(a.asInstanceOf[Product], last + 1, out)

  override def runFirst(a: Product, n: Int, out: StringBuilder) = p.runFirst(a, last, out) match {
    case failure: Failure   => failure
    case out: StringBuilder => q.asInstanceOf[Printer[Any]].run(a.productElement(last), out)
  }
}
