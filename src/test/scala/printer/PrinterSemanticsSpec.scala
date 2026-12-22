package printer

import java.util.concurrent.Callable
import java.util.concurrent.Executors

import scala.jdk.CollectionConverters._

import org.scalatest.wordspec.AnyWordSpec
import printer.Printer._
import printer.PrinterOps._

/** Pins down outputs and errors which every implementation of the printers has to preserve. */
class PrinterSemanticsSpec extends AnyWordSpec with PrinterAssertions {

  private val comma = prefix(",")

  "Primitive printers" should {
    "append their value" in {
      prints(int, Int.MaxValue)("2147483647")
      prints(int, Int.MinValue)("-2147483648")
      prints(double, 0d)("0.0")
      prints(double, -0d)("-0.0")
      prints(double, 1234567.125)("1234567.125")
      prints(double, 0.001)("0.001")
      prints(double, 9999999.5)("9999999.5")
      prints(char, '€')("€")
      prints(whitespace, ())(" ")
      prints(newline, ())("\n")
      prints(prefix(""), ())("")
      prints(prefix("ä€"), ())("ä€")
      prints(always[Int](), 1)("")
      fails(never[Int](), 1)("fail", "1")
      fails(never[Unit]("x"), ())("x", "()")
    }

    "print doubles without an exponent" in {
      prints(double, 1e7)("10000000")
      prints(double, -1.25e10)("-12500000000")
      prints(double, 1e-5)("0.00001")
      prints(double, -9.99e-4)("-0.000999")
      val random  = new scala.util.Random(42)
      val doubles = Iterator.continually(java.lang.Double.longBitsToDouble(random.nextLong())).filter(_.isFinite)
      (doubles.take(1000) ++ List(Double.MinValue, Double.MaxValue, Double.MinPositiveValue)).foreach { d =>
        assert(
          double.print(d, new StringBuilder).map(s => parser.Parser.double.parse(s.toString)) == Right((Right(d), ""))
        )
      }
    }

    "append strings only if they match" in {
      prints(literal("ab"), "ab")("ab")
      fails(literal("ab"), "a")("ab", "a")
      fails(literal("ab"), "")("ab", "")
      prints(prefix(_.isLetter), "ab")("ab")
      prints(prefix(_.isLetter), "")("")
      fails(prefix(_.isLetter), "a1")("a1 to match the prefix", "a1")
    }
  }

  "Sequences" should {
    "print each value in order" in {
      prints(prefix("a").skip(comma).take(int).skip(comma).zip(int.skip(comma).zip(char)), (1, (2, 'x')))("a,1,2,x")
      prints(int.skip(comma).skip(comma), 1)("1,,")
      prints(int.zip(comma), (1, ()))("1,")
      prints(comma.zip(comma), ((), ()))(",,")
      prints(comma.take(comma.take(int)).skip(comma.skip(newline)), 1)(",,1,\n")
      prints(comma.take(comma).take(int), 1)(",,1")
    }

    "print optional printers only if they are defined" in {
      prints(int.skipOpt(Some(comma)).skipOpt(None).skipOpt(Some(newline)), 1)("1,\n")
      prints(int.skipOpt(None), 1)("1")
    }

    "be of any length" in {
      val p = List.fill(100000)(comma).foldLeft(int)(_.skip(_))
      prints(p, 1)("1" + "," * 100000)
      fails(p.skip(never("x")), 1)("x", "()")
    }

    "fail with the first error" in {
      val p = literal("a").skip(comma).zip(literal("b")).zip(int.skip(never("x")))
      fails(p, (("c", "d"), 1))("a", "c")
      fails(p, (("a", "d"), 1))("b", "d")
      fails(p, (("a", "b"), 1))("x", "()")
    }
  }

  "Conversions" should {
    "print the converted value" in {
      prints(int.contraMapSuccess[String](_.length), "abc")("3")
      prints(int.zip(int).contraMapSuccess[Int](i => (i, i + 1)).skip(comma), 1)("12,")
      prints(int.contraMap[String](s => s.toIntOption.toRight(new NumberFormatException(s))), "12")("12")
    }

    "fail with the reason and what is printed so far" in {
      val p = int.contraMap[String](s => s.toIntOption.toRight(new NumberFormatException(s"no int: $s")))
      fails(p, "a")("no int: a", "> ")
      fails(comma.take(p), "a")("no int: a", "> ,")
      fails(int.contraMap[Int](_ => Left(new RuntimeException)), 1)(null, "> ")
    }

    "map a constant to a printer" in {
      prints(prefix("one").map(_ => 1), 1)("one")
      fails(prefix("one").map(_ => 1), 2)("1", "2")
      prints(oneOf(prefix("yes").map(_ => true), prefix("no").map(_ => false)).skip(comma), false)("no,")
    }
  }

  "Alternatives" should {
    "print the first match" in {
      val p = oneOf(literal("a"), literal("b"), prefix(_.isDigit))
      List("a", "b", "123").foreach(s => prints(p, s)(s))
      prints(comma.take(p).skip(comma), "b")(",b,")
      prints(oneOf(List(p)), "b")("b")
    }

    "discard what a failed alternative printed" in {
      prints(comma.skip(never("x")).or(newline), ())("\n")
      prints(comma.skip(oneOf(comma.skip(never("x")), newline.skip(comma).skip(never("y")), newline)), ())(",\n")
      prints(int.zeroOrMore(comma, never("x")).or(always()).skip(newline), List(1, 2))("\n")
    }

    "join all expectations and report the value" in {
      fails(literal("a").or(literal("b")).or(literal("c")), "x")("a or b or c", "x")
      fails(literal("a").or(literal("b").or(literal("c"))), "x")("a or b or c", "x")
      fails(oneOf(literal("a"), prefix(_.isDigit), never("c")), "x")("a or x to match the prefix or c", "x")
      fails(comma.take(oneOf(never[Int]("a"), int.contraMap(_ => Left(new Exception("b"))))), 1)("a or b", "1")
      fails(oneOf[Int](), 1)("one printer", "1")
      fails(oneOf[Int](Nil), 1)("one printer", "1")
    }

    "be of any number" in {
      val ids = List.tabulate(100000)(_.toString)
      prints(oneOf(ids.map(literal)), "99999")("9")
      prints(oneOf(ids.zipWithIndex.map((id, i) => prefix(id).map(_ => i))), 99999)("99999")
      fails(oneOf(ids.map(literal)), "x")(ids.mkString(" or "), "x")
    }

    "not evaluate the second printer unless needed" in {
      prints(int.or(throw new IllegalStateException), 1)("1")
      assertThrows[IllegalStateException](never[Int]().or(throw new IllegalStateException).print(1, new StringBuilder))
    }

    "support recursion" in {
      case class Parens(inner: Option[Parens])
      lazy val parens: Printer[Parens] = prefix("()")
        .map(_ => Parens(None))
        .or(prefix("(").take(parens).skip(prefix(")")).contraMap(_.inner.toRight(new NoSuchElementException)))
      prints(parens, Parens(Some(Parens(Some(Parens(None))))))("((()))")
    }
  }

  "Repetitions" should {
    "print separators between and the terminator after all elements" in {
      val p = int.zeroOrMore(comma, newline)
      prints(p, Nil)("\n")
      prints(p, List(1))("1\n")
      prints(p, List(1, 2, 3))("1,2,3\n")
      prints(int.zeroOrMore(comma).zeroOrMore(newline).skip(newline), List(List(1, 2), Nil, List(3)))("1,2\n\n3\n")
      prints(int.zeroOrMore(comma), (1 to 1000).toList)((1 to 1000).mkString(","))
    }

    "fail with the first error" in {
      val a = literal("a")
      fails(a.zeroOrMore(comma), List("a", "b", "c"))("a", "b")
      fails(a.zeroOrMore(never("separator")), List("a", "a"))("separator", "()")
      fails(a.zeroOrMore(never("separator")), List("a", "b"))("separator", "()")
      prints(a.zeroOrMore(never("separator")), List("a"))("a")
      fails(a.zeroOrMore(comma, never("x")), List("a", "a"))("terminator: x", "> a,a")
      fails(a.zeroOrMore(comma, newline.skip(never("x"))), List("a", "a"))("terminator: x", "> a,a")
      fails(comma.take(a.zeroOrMore(comma, never("x"))), Nil)("terminator: x", "> ,")
    }

    "repeat a printer" in {
      prints(int.skip(comma).repeat(3), 1)("1,1,1,")
      prints(int.repeat(0), 1)("")
      prints(int.repeat(-1), 1)("")
      prints(whitespace.repeat(2).repeat(2).skip(comma), ())("    ,")
      fails(literal("a").repeat(2), "b")("a", "b")
      prints(literal("a").repeat(0), "b")("")
    }
  }

  "Custom printers" should {
    val quoted: Printer[String] = Printer {
      case (s, out) =>
        if (s.contains('"')) Left(PrintingError("no quotes", s)) else Right(out.append('"').append(s).append('"'))
    }

    "be composable like all others" in {
      prints(quoted, "a")("\"a\"")
      prints(comma.take(quoted).skip(comma), "a")(",\"a\",")
      prints(quoted.zeroOrMore(comma), List("a", "b"))("\"a\",\"b\"")
      prints(quoted.or(prefix(_ => true)), "\"")("\"")
      fails(comma.take(quoted), "\"")("no quotes", "\"")
      fails(quoted.or(never("x")), "\"")("no quotes or x", "\"")
    }

    "be free to replace what is printed so far" in {
      val shout: Printer[Unit] = Printer((_, out) => Right(new StringBuilder(out.toString.toUpperCase)))
      assert(
        prefix("a").skip(shout).skip(prefix("b")).print((), new StringBuilder("x")).map(_.toString) == Right("XAb")
      )
    }

    "nest further prints" in {
      val p = Printer[(Int, Int)] {
        case ((a, b), out) => int.skip(comma).skip(int.contraMapSuccess(_ => b)).print(a, out)
      }
      prints(comma.take(p).skip(newline), (1, 2))(",1,2\n")
    }
  }

  "A printer" should {
    "append to the given builder and return it" in {
      val out = new StringBuilder("a")
      assert(comma.take(int).print(1, out).exists(_ eq out))
      assert(out.toString == "a,1")
    }

    "leave the given builder as it was if it fails" in {
      val out    = new StringBuilder("a")
      val custom = Printer[Int]((_, out) => { out.append("b"); Left(PrintingError("x", "y")) })
      assert(comma.take(int).skip(never("x")).print(1, out) == Left(PrintingError("x", "()")))
      assert(custom.print(1, out) == Left(PrintingError("x", "y")))
      assert(out.toString == "a")
    }

    "be reusable and thread safe" in {
      val p =
        comma.take(int).skip(comma).zip(int.zeroOrMore(comma)).take(oneOf(literal("a"), literal("b"))).skip(newline)
      val pool = Executors.newFixedThreadPool(8)
      val runs = List.fill[Callable[Boolean]](64) { () =>
        (1 to 50).forall(i => p.print((i, List(1, 2), "b"), new StringBuilder).map(_.toString) == Right(s",$i,1,2b\n"))
      }
      try assert(pool.invokeAll(runs.asJava).asScala.forall(_.get()))
      finally pool.shutdown()
    }
  }

  "A printing error" should {
    "describe what was expected and found" in {
      val e = PrintingError("a", "b\nc")
      assert(e.getMessage == "\nPrinting error:\n\nExpected:\na\n\nFound:\nb\nc")
      assert(PrintingError("a", "| b |\n  | c |").getMessage.endsWith("Found:\n| b |\n  | c |"))
      assert(e.getLocalizedMessage == e.getMessage)
      assert(e.getStackTrace.isEmpty)
    }
  }
}
