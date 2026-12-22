package printer

import scala.util.Random

import org.scalatest.wordspec.AnyWordSpec
import printer.Printer._
import printer.PrinterOps._

/** Compares the printers with a naive but obviously correct model of their semantics for random printers and values. */
class PrinterModelSpec extends AnyWordSpec {

  private enum Type {
    case Str, Num, Empty
    case Tuple(ts: List[Type])
    case Items(t: Type)
  }

  private enum Grammar {
    case Show
    case Fixed(s: String)
    case Constant(g: Grammar, value: Any)
    case Literal(s: String)
    case While(chars: String)
    case Always
    case Never(expected: String)
    case Total(g: Grammar)
    case Partial(g: Grammar, error: Option[String])
    case Zip(a: Grammar, b: Grammar)
    case Skip(a: Grammar, b: Grammar)
    case SkipOpt(a: Grammar, b: Option[Grammar])
    case Take(a: Grammar, b: Grammar)
    case Take3(a: Grammar, b: Grammar, c: Grammar)
    case Take4(ab: Grammar, c: Grammar, d: Grammar)
    case Or(a: Grammar, b: Grammar)
    case OneOf(gs: List[Grammar])
    case Many(g: Grammar, separator: Grammar, terminator: Grammar)
    case Repeat(g: Grammar, times: Int)
    case Custom(g: Grammar)
  }

  import Type._
  import Grammar._

  /** Either the expectation and what was found instead or everything printed so far. */
  private type Result = Either[(String, String), String]

  private def model(g: Grammar, a: Any, out: String): Result = g match {
    case Show               => Right(out + a)
    case Fixed(s)           => Right(out + s)
    case Constant(g, value) => if (a == value) model(g, (), out) else Left((value.toString, a.toString))
    case Literal(s)         => if (a.toString.startsWith(s)) Right(out + s) else Left((s, a.toString))
    case While(chars)       =>
      if (a.toString.forall(chars.contains(_))) Right(out + a) else Left((s"$a to match the prefix", a.toString))
    case Always              => Right(out)
    case Never(e)            => Left((e, a.toString))
    case Total(g)            => model(g, a, out)
    case Partial(g, None)    => model(g, a, out)
    case Partial(_, Some(e)) => Left((e, out))
    case Zip(g, h)           => a match { case (a, b) => model(g, a, out).flatMap(model(h, b, _)) }
    case Skip(g, h)          => model(g, a, out).flatMap(model(h, (), _))
    case SkipOpt(g, h)       => h.fold(model(g, a, out))(h => model(Skip(g, h), a, out))
    case Take(g, h)          => model(g, (), out).flatMap(model(h, a, _))
    case Take3(g, h, i)      =>
      a match { case (a, b, c) => model(g, a, out).flatMap(model(h, b, _)).flatMap(model(i, c, _)) }
    case Take4(gh, i, j) =>
      a match { case (a, b, c, d) => model(gh, (a, b), out).flatMap(model(i, c, _)).flatMap(model(j, d, _)) }
    case Or(g, h)        => model(OneOf(List(g, h)), a, out)
    case OneOf(Nil)      => Left(("one printer", a.toString))
    case OneOf(g :: Nil) => model(g, a, out)
    case OneOf(gs)       =>
      val results = gs.map(model(_, a, out))
      results.find(_.isRight).getOrElse(Left((results.flatMap(_.left.toOption).map(_._1).mkString(" or "), a.toString)))
    case Many(g, separator, terminator) =>
      val as    = a.asInstanceOf[List[Any]]
      val steps = as.map(a => (g, a)).flatMap(step => List((separator, ()), step)).drop(1)
      steps
        .foldLeft[Result](Right(out)) { case (out, (g, a)) => out.flatMap(model(g, a, _)) }
        .flatMap(out => model(terminator, (), out).left.map((e, _) => (s"terminator: $e", out)))
    case Repeat(g, times) => (1 to times).foldLeft[Result](Right(out))((out, _) => out.flatMap(model(g, a, _)))
    case Custom(g)        => model(g, a, out)
  }

  private def build[A](g: Grammar): Printer[A] = {
    val p: Printer[?] = g match {
      case Show               => prefix(_ => true).contraMapSuccess[Any](_.toString)
      case Fixed(s)           => if (s == " ") whitespace else if (s == "\n") newline else prefix(s)
      case Constant(g, value) => build[Unit](g).map(_ => value)
      case Literal(s)         => literal(s)
      case While(chars)       => prefix(chars.contains(_))
      case Always             => always()
      case Never(e)           => never(e)
      case Total(g)           => build[Any](g).contraMapSuccess[Any](identity)
      case Partial(g, e)      => build[Any](g).contraMap[Any](a => e.map(new Exception(_)).toLeft(a))
      case Zip(g, h)          => build[Any](g).zip(build[Any](h))
      case Skip(g, h)         => build[Any](g).skip(build(h))
      case SkipOpt(g, h)      => build[Any](g).skipOpt(h.map(build))
      case Take(g, h)         => build[Unit](g).take(build[Any](h))
      case Take3(g, h, i)     => build[Any](g).skip(always()).zip(build[Any](h)).take(build[Any](i))
      case Take4(gh, i, j)    => build[(Any, Any)](gh).take(build[Any](i)).skip(always()).take(build[Any](j))
      case Or(g, h)           => build[Any](g).or(build(h))
      case OneOf(gs)          => oneOf(gs.map(build[Any]))
      case Many(g, s, t)      => build[Any](g).zeroOrMore(build(s), build(t))
      case Repeat(g, times)   => build[Any](g).repeat(times)
      case Custom(g)          => Printer[Any]((a, out) => build[Any](g).print(a, out))
    }
    p.asInstanceOf[Printer[A]]
  }

  private class Generator(random: Random) {
    private def pick[A](as: A*): A = as(random.nextInt(as.size))

    private def text(max: Int) = List.fill(random.nextInt(max + 1))(pick("a", "b", ",")).mkString

    def tpe(depth: Int): Type = random.nextInt(if (depth == 0) 5 else 9) match {
      case 0 | 1 => Str
      case 2     => Num
      case 3 | 4 => Empty
      case 5 | 6 => Tuple(List.fill(2 + random.nextInt(3))(tpe(depth - 1)))
      case _     => Items(tpe(depth - 1))
    }

    def value(t: Type): Any = t match {
      case Str       => text(2)
      case Num       => random.nextInt(3)
      case Empty     => ()
      case Tuple(ts) => scala.Tuple.fromArray(ts.map(value).toArray)
      case Items(t)  => List.fill(random.nextInt(4))(value(t))
    }

    private def leaf(t: Type): Grammar = (t, random.nextInt(8)) match {
      case (_, 0)     => Never(pick("x", "y"))
      case (_, 1)     => Always
      case (Str, 2)   => While(text(3))
      case (Str, _)   => Literal(text(2))
      case (Num, 2)   => Constant(Fixed("n"), random.nextInt(3))
      case (Empty, _) => Fixed(pick("a", "b", ",", " ", "\n", ""))
      case _          => Show
    }

    def grammar(t: Type, depth: Int): Grammar =
      if (depth == 0) leaf(t)
      else {
        def g(t: Type) = grammar(t, depth - 1 - random.nextInt(depth))
        (t, random.nextInt(14)) match {
          case (Tuple(List(a, b)), 0 | 1 | 2 | 3 | 4)       => Zip(g(a), g(b))
          case (Tuple(List(a, b, c)), 0 | 1 | 2 | 3 | 4)    => Take3(g(a), g(b), g(c))
          case (Tuple(List(a, b, c, d)), 0 | 1 | 2 | 3 | 4) => Take4(g(Tuple(List(a, b))), g(c), g(d))
          case (Items(t), 0 | 1 | 2 | 3 | 4)                => Many(g(t), pick(Fixed(","), g(Empty)), pick(Always, g(Empty)))
          case (_, 5)                                       => Total(g(t))
          case (_, 6)                                       => Partial(g(t), Option.when(random.nextBoolean())(pick("x", "y")))
          case (_, 7 | 8)                                   => Skip(g(t), g(Empty))
          case (_, 9)                                       => SkipOpt(g(t), Option.when(random.nextBoolean())(g(Empty)))
          case (_, 10)                                      => Take(g(Empty), g(t))
          case (_, 11)                                      => Or(g(t), g(t))
          case (_, 12)                                      => OneOf(List.fill(random.nextInt(5))(g(t)))
          case (_, 13)                                      => pick(Repeat(g(t), random.nextInt(4) - 1), Custom(g(t)))
          case _                                            => leaf(t)
        }
      }
  }

  "The printers" should {
    "behave like the model" in {
      val seed      = Random.nextInt()
      val generator = new Generator(new Random(seed))
      var printed   = 0
      (1 to 20000).foreach { _ =>
        val tpe     = generator.tpe(2)
        val grammar = generator.grammar(tpe, 5)
        val printer = build[Any](grammar)
        (1 to 5).foreach { _ =>
          val value    = generator.value(tpe)
          val expected = model(grammar, value, "> ").left.map(PrintingError(_, _))
          if (expected.isRight) printed += 1
          val actual = printer.print(value, new StringBuilder("> ")).map(_.toString)
          assert(actual == expected, s"for $grammar on $value with seed $seed")
        }
      }
      info(s"$printed of 100000 values were printed")
    }
  }
}
