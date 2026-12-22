package parser

import java.util.Arrays

import scala.collection.mutable.ListBuffer

private[parser] final class Custom[A](f: String => (Either[ParsingError, A], String)) extends Parser[A] {
  def run(in: Cursor) = f(in.rest) match {
    case (Right(a), rest) =>
      in.moveTo(rest, 0)
      a
    case (Left(e), _) => in.fail(e.expected, e.found, 0)
  }
}

private[parser] final class Literal[A](override val literal: String, a: A) extends Parser[A] {
  def run(in: Cursor) =
    if (in.input.startsWith(literal, in.position)) {
      in.position += literal.length
      a
    } else in.fail(literal)
}

private[parser] final class Mapped[A, B](p: Parser[A], f: A => B) extends Parser[B] {
  override def literal: String = p.literal

  def run(in: Cursor) = {
    val a = p.run(in)
    if (a.failed) Failed else f(a.value)
  }
}

private[parser] final class FlatMapped[A, B](p: Parser[A], f: A => Parser[B]) extends Parser[B] {
  override def literal: String = p.literal

  def run(in: Cursor) = {
    val a = p.run(in)
    if (a.failed) Failed else f(a.value).run(in)
  }
}

private[parser] final class Optional[A](p: Parser[A]) extends Parser[Option[A]] {
  def run(in: Cursor) = {
    val input    = in.input
    val position = in.position
    val a        = p.run(in)
    if (a.failed) {
      in.moveTo(input, position)
      None
    } else Some(a.value)
  }
}

private[parser] final class Or[A](p: Parser[A], that: () => Parser[A]) extends Parser[A] {

  /** Evaluated on demand to support recursive parsers. */
  private lazy val q = that()

  def run(in: Cursor) = {
    val input    = in.input
    val position = in.position
    val a        = p.run(in)
    if (!a.failed) a
    else {
      val e1 = in.expected
      in.moveTo(input, position)
      val b = q.run(in)
      if (b.failed) {
        val e2 = in.expected
        in.expected = Lazy(() => s"$e1 or $e2")
      }
      b
    }
  }
}

/** Tries only those alternatives whose literal may match. */
private[parser] final class OneOf[A](ps: Array[Parser[A]]) extends Parser[A] {

  private lazy val selection = Selection(ps.map(_.literal), Array.range(0, ps.length), 0)

  def run(in: Cursor): A | Failed.type = {
    val input                = in.input
    val position             = in.position
    val selected             = selection.select(input, position)
    var failures: Array[Any] = null
    var i                    = 0
    while (i < selected.length) {
      val a = ps(selected(i)).run(in)
      if (!a.failed) return a
      if (failures == null) failures = new Array(selected.length)
      failures(i) = in.expected
      in.moveTo(input, position)
      i += 1
    }
    val expected = Lazy { () =>
      ps.indices
        .map { i =>
          val tried = Arrays.binarySearch(selected, i)
          if (tried >= 0) failures(tried) else ps(i).literal
        }
        .mkString(" or ")
    }
    if (selected.lastOption.contains(ps.length - 1)) in.expected = expected else in.fail(expected)
    Failed
  }
}

/**
 * Selects the candidates which may match by the literals they start with. This is a trie, which skips common prefixes,
 * compares only the lower bits of a char and is built on demand. So it may select too many candidates, but never misses
 * one.
 *
 * @param depth
 *   position up to which the literals are already compared
 */
private[parser] final class Selection(literals: Array[String], candidates: Array[Int], depth: Int) {

  /** The next position at which the literals differ or end, or -1 if there are too few left to distinguish them. */
  private val branch: Int = {
    var first: String = null
    var end           = 0
    var count         = 0
    var i             = 0
    while (i < candidates.length) {
      val literal = literals(candidates(i))
      if (literal != null && literal.length > depth) {
        count += 1
        if (first == null) {
          first = literal
          end = literal.length
        } else {
          var j = depth
          while (j < end && j < literal.length && literal.charAt(j) == first.charAt(j)) j += 1
          end = j
        }
      }
      i += 1
    }
    if (count > 2) end else -1
  }

  private val children: Array[Selection] = if (branch == -1) null else new Array(33)

  def select(input: String, position: Int): Array[Int] =
    if (branch == -1) candidates
    else {
      val i     = position + branch
      val slot  = if (i < input.length) input.charAt(i) & 31 else 32
      var child = children(slot)
      if (child == null) {
        child = new Selection(literals, matching(slot), branch + 1)
        children(slot) = child
      }
      child.select(input, position)
    }

  /** The candidates whose literal ends before `branch` or continues with a char of the given slot. */
  private def matching(slot: Int): Array[Int] = {
    val matching = new Array[Int](candidates.length)
    var n        = 0
    var i        = 0
    while (i < candidates.length) {
      val literal = literals(candidates(i))
      if (literal == null || literal.length <= branch || (literal.charAt(branch) & 31) == slot) {
        matching(n) = candidates(i)
        n += 1
      }
      i += 1
    }
    Arrays.copyOf(matching, n)
  }
}

/**
 * Runs `p` and then `q`, but keeps only the value of `p`.
 *
 * @param depth
 *   how deep the calls of `run` are nested, because `p` is one of these parsers as well
 */
private[parser] final class Skip[A](private val p: Parser[A], private val q: Parser[?], private val depth: Int)
    extends Parser[A] {

  override def literal: String = p.literal

  def run(in: Cursor) = {
    val a = p.run(in)
    if (a.failed || q.run(in).failed) Failed else a
  }

  override def runInto(in: Cursor, values: Array[Any]) = p.runInto(in, values) && !q.run(in).failed
}

private[parser] object Skip {
  inline private val MaxDepth = 500

  /** Starts a new chain within the last parser if `p` is nested too deep, so that long chains don't exceed the stack. */
  def apply[A](p: Parser[A], q: Parser[?]): Parser[A] = p match {
    case p: Skip[A] if p.depth < MaxDepth => new Skip(p, q, p.depth + 1)
    case p: Skip[A]                       =>
      p.q match {
        case last: Skip[?] if last.depth >= MaxDepth => new Skip(p, q, p.depth + 1)
        case last                                    => new Skip(p.p, Skip(last, q), p.depth)
      }
    case _ => new Skip(p, q, 1)
  }
}

/** Runs `p` and then `q`, but keeps only the value of `q`. */
private[parser] final class Take0[A](p: Parser[?], q: Parser[A]) extends Parser[A] {
  override def literal: String = p.literal

  def run(in: Cursor) = if (p.run(in).failed) Failed else q.run(in)
}

private[parser] final class Zip[A, B](p: Parser[A], q: Parser[B]) extends Parser[(A, B)] {
  override def literal: String = p.literal

  def run(in: Cursor): (A, B) | Failed.type = {
    val a = p.run(in)
    if (a.failed) return Failed
    val b = q.run(in)
    if (b.failed) Failed else (a.value, b.value)
  }

  override def runInto(in: Cursor, values: Array[Any]) = {
    val a = p.run(in)
    values(0) = a
    !a.failed && {
      val b = q.run(in)
      values(1) = b
      !b.failed
    }
  }
}

/** Appends the value of `q` to the tuple of `n` elements parsed by `p`. */
private[parser] final class Take[A](p: Parser[?], n: Int, q: Parser[?]) extends Parser[A] {
  override def literal: String = p.literal

  def run(in: Cursor) = {
    val values = new Array[Any](n + 1)
    if (runInto(in, values)) Tuple.fromArray(values).asInstanceOf[A] else Failed
  }

  override def runInto(in: Cursor, values: Array[Any]) =
    p.runInto(in, values) && {
      val a = q.run(in)
      values(n) = a
      !a.failed
    }
}

private[parser] final class Many[A](p: Parser[A], separator: Parser[Unit], terminator: Parser[Unit], minimum: Int)
    extends Parser[List[A]] {

  def run(in: Cursor) = {
    val as       = ListBuffer.empty[A]
    var input    = in.input
    var position = in.position
    var a        = p.run(in)
    while (!a.failed) {
      as += a.value
      val before = in.input
      val start  = in.position
      input = before
      position = start
      if (separator.run(in).failed) a = Failed
      else {
        input = in.input
        position = in.position
        a = p.run(in)
        if (!a.failed && in.isAt(before, start)) a = Failed
      }
    }
    in.moveTo(input, position)
    if (terminator.run(in).failed) {
      val e = in.expected
      in.expected = Lazy(() => s"terminator: $e")
      Failed
    } else if (as.size < minimum) in.fail(s"minimum of $minimum elements")
    else as.toList
  }
}

private[parser] final class All[A](p: Parser[A], separator: Parser[Unit]) extends Parser[List[A]] {

  def run(in: Cursor): List[A] | Failed.type = {
    val as = ListBuffer.empty[A]
    while (!in.isEmpty) {
      val input    = in.input
      val position = in.position
      if (as.nonEmpty && separator.run(in).failed) {
        val e = in.expected
        in.expected = Lazy(() => s"separator: $e")
        return Failed
      }
      val a = p.run(in)
      if (a.failed) return Failed
      if (as.nonEmpty && in.isAt(input, position)) return in.fail("end of input")
      as += a.value
    }
    as.toList
  }
}
