package parser

/** Returned by [[Parser.run]] in place of a value. The reason is kept by the [[Cursor]]. */
private[parser] object Failed {
  extension [A](result: A | Failed.type) {
    inline def failed: Boolean = result.asInstanceOf[AnyRef] eq Failed
    inline def value: A        = result.asInstanceOf[A]
  }
}

/** The position up to which `input` is consumed and the reason of the latest failure. */
private[parser] final class Cursor(var input: String) {

  var position = 0

  /** Rendered by `toString`, but only if the failure is reported. */
  var expected: Any = ""

  private var foundIn = input
  private var foundAt = 0

  def rest: String = input.substring(position)

  def isEmpty: Boolean = position == input.length

  def moveTo(input: String, position: Int): Unit = {
    this.input = input
    this.position = position
  }

  /** Returns the input up to `end` and continues at `next`. */
  def take(end: Int, next: Int): String = {
    val taken = input.substring(position, end)
    position = next
    taken
  }

  /** Same as `input.indexOf`, but takes the much faster search for a char if possible. */
  def indexOf(string: String, from: Int): Int =
    if (string.length == 1) input.indexOf(string.charAt(0), from) else input.indexOf(string, from)

  /** Whether the rest is the same as at the given position. */
  def isAt(input: String, position: Int): Boolean = {
    val length = this.input.length - this.position
    length == input.length - position &&
    ((this.input eq input) || this.input.regionMatches(this.position, input, position, length))
  }

  /** Fails at the current position. */
  def fail(expected: Any): Failed.type = fail(expected, input, position)

  def fail(expected: Any, foundIn: String, foundAt: Int): Failed.type = {
    this.expected = expected
    this.foundIn = foundIn
    this.foundAt = foundAt
    Failed
  }

  def error: ParsingError = ParsingError(String.valueOf(expected), foundIn.substring(foundAt))
}

/** Postpones the rendering of an expectation. */
private[parser] final class Lazy(render: () => String) {
  override def toString: String = render()
}
