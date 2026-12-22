package parser

import scala.util.Random

import org.scalatest.wordspec.AnyWordSpec
import parser.Parser._
import parser.ParserOps._

/**
 * Compares the parsers with a naive but obviously correct model of their semantics, which works on the remaining input as
 * a string, for random grammars and inputs.
 */
class ParserModelSpec extends AnyWordSpec {

  private enum Grammar {
    case Always(value: Int)
    case Never(expected: String)
    case AnyChar, AnyInt, AnyDouble, AnyBoolean, Sign, Space, Spaces, Newline, End, Rest
    case Prefix(s: String)
    case Literal(s: String)
    case While(chars: String)
    case To(s: String)
    case Until(s: String)
    case Range(from: String, to: String)
    case Mapped(g: Grammar)
    case FlatMapped(g: Grammar, next: List[Grammar])
    case Custom(g: Grammar)
    case Zip(a: Grammar, b: Grammar)
    case Skip(a: Grammar, b: Grammar)
    case Take(a: Grammar, b: Grammar)
    case Take3(a: Grammar, b: Grammar, c: Grammar)
    case Take4(a: Grammar, b: Grammar, c: Grammar, d: Grammar)
    case Or(a: Grammar, b: Grammar)
    case OneOf(gs: List[Grammar])
    case Option(g: Grammar)
    case Not(g: Grammar)
    case Many(g: Grammar, separator: Grammar, terminator: Grammar, minimum: Int)
    case All(g: Grammar, separator: Grammar)
  }

  import Grammar._

  /** Either the expectation and what was found instead or the value and the rest. */
  private type Result = Either[(String, String), (Any, String)]

  private def model(g: Grammar, in: String): Result = {
    def cond(ok: Boolean, value: => Any, length: => Int, expected: String): Result =
      if (ok) Right((value, in.drop(length))) else Left((expected, in))

    def sequence(gs: Grammar*)(result: Seq[Any] => Any): Result =
      gs.foldLeft[Either[(String, String), (Seq[Any], String)]](Right((Nil, in))) { (acc, g) =>
        acc.flatMap((as, rest) => model(g, rest).map((a, rest) => (as :+ a, rest)))
      }.map((as, rest) => (result(as), rest))

    def number(accept: String => Boolean) = {
      val signs = in.take(1).filter("+-".contains(_)).length
      val n     = in.drop(signs).inits.find(s => accept(s)).fold(0)(_.length)
      in.take(signs + n)
    }

    g match {
      case Always(a)  => Right((a, in))
      case Never(e)   => Left((e, in))
      case AnyChar    => cond(in.nonEmpty, in.head, 1, "a char")
      case Sign       => cond("+-".contains(in.take(1)) && in.nonEmpty, if (in.head == '+') 1 else -1, 1, "+ or -")
      case Space      => cond(in.headOption.exists(_.isWhitespace), (), 1, "whitespace")
      case Spaces     => Right(((), in.dropWhile(_.isWhitespace)))
      case End        => cond(in.isEmpty, (), 0, "end of input")
      case Rest       => Right((in, ""))
      case Newline    => cond(in.matches("(?s)\r?\n.*"), (), in.indexOf('\n') + 1, "newline")
      case AnyBoolean =>
        cond(
          in.startsWith("true") || in.startsWith("false"),
          in.head == 't',
          if (in.head == 't') 4 else 5,
          "true or false"
        )
      case AnyInt =>
        val n = number(_.forall(_.isDigit))
        cond(n.toIntOption.isDefined, n.toInt, n.length, "an integer")
      case AnyDouble =>
        val n = number(_.matches("\\p{Nd}*\\.?\\p{Nd}*"))
        cond(n.toDoubleOption.isDefined, n.toDouble, n.length, "a double")
      case Prefix(s)                              => cond(in.startsWith(s), (), s.length, s)
      case Literal(s)                             => cond(in.startsWith(s), s, s.length, s)
      case While(chars)                           => val s = in.takeWhile(chars.contains(_)); cond(s.nonEmpty, s, s.length, "a given prefix")
      case To(s)                                  => cond(in.contains(s), in.take(in.indexOf(s)), in.indexOf(s) + s.length, s)
      case Until(s)                               => cond(in.contains(s), in.take(in.indexOf(s)), in.indexOf(s), s)
      case Range(from, _) if !in.startsWith(from) => Left((s"string to start with $from as a lower bound", in))
      case Range(from, to)                        =>
        val end = in.indexOf(to, from.length)
        cond(end != -1, in.take(end), end, s"string to contain $to as a upper bound")
      case Mapped(g)           => model(g, in).map((a, rest) => (s"<$a>", rest))
      case FlatMapped(g, next) => model(g, in).flatMap((a, rest) => model(next(choose(a, next.size)), rest))
      case Custom(g)           => model(g, in)
      case Zip(a, b)           => sequence(a, b)(as => (as(0), as(1)))
      case Skip(a, b)          => sequence(a, b)(_(0))
      case Take(a, b)          => sequence(a, b)(_(1))
      case Take3(a, b, c)      => sequence(a, b, c)(as => (as(0), as(1), as(2)))
      case Take4(a, b, c, d)   => sequence(a, b, c, d)(as => (as(0), as(1), as(2), as(3)))
      case Or(a, b)            => model(OneOf(List(a, b)), in)
      case OneOf(Nil)          => Left(("one parser", in))
      case OneOf(gs)           =>
        val results = gs.map(model(_, in))
        results
          .find(_.isRight)
          .getOrElse(
            Left((results.flatMap(_.left.toOption).map(_._1).mkString(" or "), results.last.left.toOption.get._2))
          )
      case Option(g)                               => Right(model(g, in).fold(_ => (None, in), (a, rest) => (Some(a), rest)))
      case Not(g)                                  => if (model(g, in).isLeft) Right(((), in)) else Left(("not to succeed", in))
      case Many(g, separator, terminator, minimum) =>
        def loop(as: List[Any], in: String): (List[Any], String) =
          model(separator, in) match {
            case Left(_)          => (as, in)
            case Right((_, rest)) =>
              model(g, rest) match {
                case Right((_, rest)) if rest == in => (as, in)
                case Right((a, rest))               => loop(as :+ a, rest)
                case Left(_)                        => (as, rest)
              }
          }
        val (as, rest) = model(g, in).fold(_ => (Nil, in), (a, rest) => loop(List(a), rest))
        model(terminator, rest) match {
          case Left((e, found))                       => Left((s"terminator: $e", found))
          case Right((_, rest)) if as.size >= minimum => Right((as, rest))
          case Right((_, rest))                       => Left((s"minimum of $minimum elements", rest))
        }
      case All(g, separator) =>
        def loop(as: List[Any], in: String): Result =
          if (in.isEmpty) Right((as, in))
          else
            model(separator, in) match {
              case Left((e, found)) => Left((s"separator: $e", found))
              case Right((_, rest)) =>
                model(g, rest).flatMap((a, rest) => if (rest == in) Left(("end of input", in)) else loop(as :+ a, rest))
            }
        if (in.isEmpty) Right((Nil, in)) else model(g, in).flatMap((a, rest) => loop(List(a), rest))
    }
  }

  private def choose(a: Any, n: Int) = Math.floorMod(a.hashCode, n)

  private def unit(g: Grammar): Parser[Unit] = skipFirst(build(g))

  /** Uses the library the way a grammar is usually written, so that sequences are chained. */
  private def build(g: Grammar): Parser[Any] = {
    def any[A](p: Parser[A]): Parser[Any] = p.map(a => a)
    g match {
      case Always(a)           => always(a)
      case Never(e)            => never(e)
      case AnyChar             => any(char)
      case AnyInt              => any(int)
      case AnyDouble           => any(double)
      case AnyBoolean          => any(boolean)
      case Sign                => any(sign)
      case Space               => any(whitespace)
      case Spaces              => any(zeroOrMoreSpaces)
      case Newline             => any(newline)
      case End                 => any(end)
      case Rest                => any(rest)
      case Prefix(s)           => any(prefix(s))
      case Literal(s)          => any(literal(s))
      case While(chars)        => any(prefix(chars.contains(_)))
      case To(s)               => any(prefixTo(s))
      case Until(s)            => any(prefixUntil(s))
      case Range(from, to)     => any(range(from, to))
      case Mapped(g)           => build(g).map(a => s"<$a>")
      case FlatMapped(g, next) => build(g).flatMap(a => build(next(choose(a, next.size))))
      case Custom(g)           => Parser(build(g).parse)
      case Zip(a, b)           => any(build(a).zip(build(b)))
      case Skip(a, b)          => build(a).skip(build(b))
      case Take(a, b)          => unit(a).take(build(b))
      case Take3(a, b, c)      => any(build(a).zip(build(b)).take(build(c)))
      case Take4(a, b, c, d)   =>
        any(build(a).zip(build(b)).skip(always(())).take(build(c)).skip(always(())).take(build(d)))
      case Or(a, b)           => build(a).or(build(b))
      case OneOf(gs)          => oneOf(gs.map(build))
      case Option(g)          => any(build(g).option)
      case Not(g)             => any(not(unit(g)))
      case Many(g, s, t, min) => any(build(g).many(unit(s), unit(t), min))
      case All(g, s)          => any(build(g).all(unit(s)))
    }
  }

  private class Generator(random: Random) {
    private def pick[A](as: A*): A = as(random.nextInt(as.size))

    private def text(max: Int): String =
      List.fill(random.nextInt(max + 1))(pick("a", "b", "ab", ",", "1", ";")).mkString

    def input(): String =
      List
        .fill(random.nextInt(12))(
          pick(
            "a",
            "a",
            "b",
            "ab",
            ",",
            ",",
            ";",
            "1",
            "23",
            "-4",
            "+",
            ".",
            "5.5",
            "-2147483648",
            "9007199254740993",
            " ",
            "\n",
            "\r\n",
            "true",
            "false",
            "\u0663",
            "€"
          )
        )
        .mkString

    private def leaf(): Grammar = random.nextInt(24) match {
      case 0       => Always(random.nextInt(3))
      case 1       => Never(pick("x", "y"))
      case 2 | 3   => AnyChar
      case 4 | 5   => AnyInt
      case 6       => AnyDouble
      case 7       => AnyBoolean
      case 8       => Sign
      case 9       => Space
      case 10      => Spaces
      case 11      => Newline
      case 12      => End
      case 13      => Rest
      case 14 | 15 => Prefix(text(2))
      case 16 | 17 => Literal(text(2))
      case 18 | 19 => While(text(3))
      case 20 | 21 => To(text(2))
      case 22      => Until(text(2))
      case _       => Range(text(1), text(1))
    }

    def grammar(depth: Int): Grammar =
      if (depth == 0) leaf()
      else {
        def g() = grammar(depth - 1 - random.nextInt(depth))
        random.nextInt(20) match {
          case 0       => leaf()
          case 1       => Mapped(g())
          case 2       => FlatMapped(g(), List.fill(1 + random.nextInt(3))(g()))
          case 3       => Custom(g())
          case 4       => Zip(g(), g())
          case 5 | 6   => Skip(g(), g())
          case 7 | 8   => Take(g(), g())
          case 9       => Take3(g(), g(), g())
          case 10      => Take4(g(), g(), g(), g())
          case 11      => Or(g(), g())
          case 12      => OneOf(List.fill(random.nextInt(5))(g()))
          case 13      => OneOf(List.fill(8 + random.nextInt(8))(pick(Literal(text(3)), Skip(Prefix(text(3)), g()))))
          case 14      => Option(g())
          case 15      => Not(g())
          case 16 | 17 => Many(g(), pick(Always(0), Prefix(","), g()), pick(Always(0), g()), random.nextInt(3))
          case _       => All(g(), pick(Always(0), Prefix(","), g()))
        }
      }
  }

  "The parsers" should {
    "behave like the model" in {
      val seed      = Random.nextInt()
      val generator = new Generator(new Random(seed))
      var parsed    = 0
      (1 to 20000).foreach { _ =>
        val grammar = generator.grammar(4)
        val parser  = build(grammar)
        (1 to 5).foreach { _ =>
          val input    = generator.input()
          val expected = model(grammar, input).fold(
            (expected, found) => (Left(ParsingError(expected, found)), input),
            (value, rest) => (Right(value), rest)
          )
          if (expected._1.isRight) parsed += 1
          assert(parser.parse(input) == expected, s"for $grammar on ${pprint(input)} with seed $seed")
        }
      }
      info(s"$parsed of 100000 inputs were accepted")
    }
  }

  private def pprint(s: String) = "\"" + s.replace("\n", "\\n").replace("\r", "\\r") + "\""
}
