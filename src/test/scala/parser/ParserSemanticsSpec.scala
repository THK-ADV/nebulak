package parser

import java.util.concurrent.Callable
import java.util.concurrent.Executors

import scala.jdk.CollectionConverters._

import org.scalatest.wordspec.AnyWordSpec
import parser.Parser._
import parser.ParserOps._

/** Pins down results, rests and errors which every implementation of the parsers has to preserve. */
class ParserSemanticsSpec extends AnyWordSpec with ParserAssertions {

  private val comma = prefix(",")

  "Primitive parsers" should {
    "parse ints up to the limits" in {
      succeeds(int, "2147483647;")(Int.MaxValue, ";")
      succeeds(int, "-2147483648;")(Int.MinValue, ";")
      succeeds(int, "0")(0, "")
      succeeds(int, "-0")(0, "")
      succeeds(int, "00000000000000012a")(12, "a")
      fails(int, "2147483648")("an integer", "2147483648")
      fails(int, "-2147483649")("an integer", "-2147483649")
      fails(int, "99999999999999999999")("an integer", "99999999999999999999")
      fails(int, "-99999999999999999999")("an integer", "-99999999999999999999")
      fails(int, "21474836470")("an integer", "21474836470")
      fails(int, "-21474836480")("an integer", "-21474836480")
    }

    "not parse ints without digits" in
      List("", "+", "-", "--1", "+-1", " 1", "a").foreach(s => fails(int, s)("an integer", s))

    "parse unicode digits as int but not as double" in {
      succeeds(int, "\u0663\u0664x")(34, "x")
      fails(double, "\u0663\u0664x")("a double", "\u0663\u0664x")
      fails(double, "1\u0663x")("a double", "1\u0663x")
    }

    "parse doubles" in {
      succeeds(double, "0.1")(0.1, "")
      succeeds(double, "007.50€")(7.5, "€")
      succeeds(double, "+.5")(0.5, "")
      succeeds(double, "1..2")(1, ".2")
      succeeds(double, "3.141592653589793238462643383279")(Math.PI, "")
      succeeds(double, "9007199254740993")(9007199254740992d, "")
      succeeds(double, "0.000000000000000000000000000001")(1e-30, "")
      succeeds(double, "123456789012345678901234567890")(1.2345678901234568e29, "")
      succeeds(double, "1" * 400)(Double.PositiveInfinity, "")
      assert(1 / double.parse("-0")._1.toOption.get == Double.NegativeInfinity)
    }

    "not parse doubles without digits" in
      List("", ".", "-", "-.", "..1", "+-1", " 1", "a", "NaN", "Infinity").foreach(s => fails(double, s)("a double", s))

    "parse booleans case sensitive and as a prefix" in {
      succeeds(boolean, "trueish")(true, "ish")
      succeeds(boolean, "falsetrue")(false, "true")
      List("", "tru", "True", "fals").foreach(s => fails(boolean, s)("true or false", s))
    }

    "treat every java whitespace as whitespace" in {
      val spaces = " \t\n\r\u000b\f\u001c\u2003\u2028"
      succeeds(zeroOrMoreSpaces, spaces + "a ")((), "a ")
      succeeds(zeroOrMoreSpaces, spaces)((), "")
      succeeds(zeroOrMoreSpaces, "")((), "")
      succeeds(zeroOrMoreSpaces, "\u00a0a")((), "\u00a0a")
      spaces.foreach(c => succeeds(whitespace, s"${c}a")((), "a"))
      List("", "\u00a0", "a").foreach(s => fails(whitespace, s)("whitespace", s))
    }

    "parse a single newline" in {
      succeeds(newline, "\n\n")((), "\n")
      succeeds(newline, "\r\n\n")((), "\n")
      List("", "\r", "\rn", " \n").foreach(s => fails(newline, s)("newline", s))
    }

    "parse chars, ends and rests" in {
      succeeds(char, "€")('€', "")
      succeeds(end, "")((), "")
      succeeds(rest, "")("", "")
      fails(end, "\n")("end of input", "\n")
    }
  }

  "String parsers" should {
    "match an empty prefix anywhere" in {
      succeeds(prefix(""), "ab")((), "ab")
      succeeds(literal(""), "")("", "")
      succeeds(prefixTo(""), "ab")("", "ab")
      succeeds(prefixUntil(""), "ab")("", "ab")
    }

    "not match a prefix longer than the input" in {
      fails(prefix("abc"), "ab")("abc", "ab")
      fails(literal("ab"), "a")("ab", "a")
    }

    "split at the first delimiter" in {
      succeeds(prefixTo("::"), "a:b::c::d")("a:b", "c::d")
      succeeds(prefixTo("::"), "::")("", "")
      succeeds(prefixTo("\n"), "\na")("", "a")
      succeeds(prefixUntil("\n"), "\na")("", "\na")
      succeeds(prefixUntil("::"), "a:b::c")("a:b", "::c")
      succeeds(prefixUntil("\n"), "ä€\n")("ä€", "\n")
      fails(prefixTo("::"), "a:b")("::", "a:b")
      fails(prefixTo("a"), "")("a", "")
    }

    "take the longest prefix which satisfies a predicate" in {
      val isA: Char => Boolean = _ == 'a'
      succeeds(prefix(isA), "aaba")("aa", "ba")
      succeeds(prefix(isA), "aa")("aa", "")
      succeeds(prefix(_ != '\n'), "ä€ b\nc")("ä€ b", "\nc")
      fails(prefix(isA), "ba")("a given prefix", "ba")
    }

    "include the lower but not the upper bound of a range" in {
      succeeds(range("a", "c"), "abcabc")("ab", "cabc")
      succeeds(range("a", "b"), "ab")("a", "b")
      succeeds(range("---", "---"), "---\na\n---\n")("---\na\n", "---\n")
      succeeds(range("a:", ":"), "a:b:c")("a:b", ":c")
      fails(range("a:", ":"), "a:b")("string to contain : as a upper bound", "a:b")
      fails(range("a", "b"), "")("string to start with a as a lower bound", "")
    }
  }

  "Sequences" should {
    "report where they failed but leave the whole input" in {
      val p = prefix("a").skip(comma).take(int).skip(comma).zip(int.skip(comma).zip(char))
      succeeds(p, "a,1,2,xyz")((1, (2, 'x')), "yz")
      fails(p, "b,1,2,x")("a", "b,1,2,x")
      fails(p, "a;1,2,x")(",", ";1,2,x")
      fails(p, "a,x,2,x")("an integer", "x,2,x")
      fails(p, "a,1;2,x")(",", ";2,x")
      fails(p, "a,1,2;x")(",", ";x")
      fails(p, "a,1,2,")("a char", "")
    }

    "keep the results they are asked for" in {
      succeeds(int.skip(comma).skip(comma), "1,,2")(1, "2")
      succeeds(int.zip(comma), "1,2")((1, ()), "2")
      succeeds(comma.zip(comma), ",,")(((), ()), "")
      succeeds(int.skip(char.zip(char)).zip(char), "1abc")((1, 'c'), "")
      succeeds(comma.take(comma.take(int)).skip(comma.zip(int)), ",,1,2")(1, "")
      succeeds(comma.skip(int).take(char), ",1a")('a', "")
      succeeds(skipFirst(int).take(skipFirst(char)).take(char), "1ab")('b', "")
    }

    "flatMap over the parsed value" in {
      val times = int.skip(char).flatMap(n => (1 to n).foldLeft(always(""))((p, _) => p.zip(char).map(_ + _)))
      succeeds(times, "3:abcd")("abc", "d")
      succeeds(times, "0:abcd")("", "abcd")
      fails(times, "3:ab")("a char", "")
      fails(times.skip(comma), "1:ab")(",", "b")
    }

    "be of any length" in {
      val p = List.fill(100000)(comma).foldLeft(int)(_.skip(_))
      succeeds(p, "1" + "," * 100001)(1, ",")
      fails(p, "1" + "," * 99999)(",", "")
    }

    "not modify results which are mapped to null or unit" in {
      succeeds(int.map(_ => null), "1a")(null, "a")
      succeeds(always(null).zip(int.map(_ => null)), "1a")((null, null), "a")
      succeeds(int.map(_ => null).option, "1a")(Some(null), "a")
      succeeds(int.map[Integer](_ => null).or(int.map(Integer.valueOf)), "1a")(null, "a")
    }
  }

  "Alternatives" should {
    "start over with the whole input" in {
      val ab = prefix("a").skip(comma).take(int)
      val ac = prefix("a").take(prefix(";")).take(char.map(_.toInt))
      succeeds(ab.or(ac), "a,1")(1, "")
      succeeds(ab.or(ac), "a;1")('1'.toInt, "")
      succeeds(oneOf(ab, ac, int), "a;1")('1'.toInt, "")
      succeeds(oneOf(ab, ac, int), "12a")(12, "a")
    }

    "join all expectations and report where the last one failed" in {
      val ab = prefix("a").skip(comma)
      val cd = prefix("a").skip(prefix("b")).skip(prefix("c"))
      fails(ab.or(cd), "abd")(", or c", "d")
      fails(cd.or(ab), "abd")("c or ,", "bd")
      fails(oneOf(ab, cd, prefix("x")), "abd")(", or c or x", "abd")
      fails(oneOf(prefix("x"), ab, cd), "abd")("x or , or c", "d")
      fails(prefix("-").take(ab.or(cd)), "-abd")(", or c", "d")
      fails(prefix("x").or(prefix("y").or(prefix("z"))), "a")("x or y or z", "a")
      fails(prefix("x").or(prefix("y")).or(prefix("z")), "a")("x or y or z", "a")
      fails(oneOf(prefix("x"), oneOf(prefix("y"), prefix("z")), never("w")), "a")("x or y or z or w", "a")
    }

    "take the first match even if later ones are longer" in {
      val ids                       = List("a", "ab", "abc", "b", "ab", "")
      def p(ids: List[String])      = oneOf(ids.zipWithIndex.map((id, i) => prefix(id).map(_ => i)))
      def first(input: String)      = ids.indexWhere(input.startsWith)
      def last(input: String)       = ids.reverse.indexWhere(input.startsWith)
      def rest(id: Int, in: String) = in.drop(ids(id).length)
      List("abcd", "abd", "ad", "bcd", "x", "").foreach { in =>
        succeeds(p(ids), in)(first(in), rest(first(in), in))
        succeeds(p(ids.reverse), in)(last(in), in.drop(ids.reverse(last(in)).length))
      }
    }

    "find each of many literals" in {
      val ids = (0 until 200).map(i => s"person.${Integer.toString(i * 7919, 36)}").toList
      val p   = oneOf(ids.sorted.reverse.map(id => literal(id).skip(newline).map(_.drop(7))))
      (1 to 3).foreach { _ =>
        ids.foreach(id => succeeds(p, s"$id\nabc")(id.drop(7), "abc"))
        fails(p, "person.?")(ids.sorted.reverse.mkString(" or "), "person.?")
        fails(p, "")(ids.sorted.reverse.mkString(" or "), "")
      }
    }

    "be of any number" in {
      val ids = List.tabulate(100000)(i => s"$i;")
      succeeds(oneOf(ids.map(literal)), "99999;a")("99999;", "a")
      fails(oneOf(ids.map(literal)), "100000;")(ids.mkString(" or "), "100000;")
      succeeds(oneOf(List.fill(100000)(never[Char]()) :+ char), "a")('a', "")
      fails(oneOf(ids.map(never[Char])), "a")(ids.mkString(" or "), "a")
    }

    "continue with the next alternative if a literal matches but the parser fails" in {
      val p = oneOf(
        literal("ab").skip(newline),
        literal("ab").skip(comma),
        literal("a"),
        literal("abc").skip(newline)
      )
      (1 to 40).foreach { _ =>
        succeeds(p, "ab\n")("ab", "")
        succeeds(p, "ab,")("ab", "")
        succeeds(p, "ab;")("a", "b;")
        succeeds(p, "abc\n")("a", "bc\n")
        fails(p, "b")("ab or ab or a or abc", "b")
      }
      val q = oneOf(literal("abc").skip(newline), literal("ab").skip(comma), literal("x"))
      val r = oneOf(literal("x"), literal("ab").skip(comma), literal("abc").skip(newline))
      (1 to 40).foreach { _ =>
        fails(q, "abc;")("newline or , or x", "abc;")
        fails(r, "abc;")("x or , or newline", ";")
      }
    }

    "not evaluate the second parser unless needed" in {
      succeeds(int.or(throw new IllegalStateException), "1")(1, "")
      assertThrows[IllegalStateException](int.or(throw new IllegalStateException).parse("a"))
    }

    "support recursion" in {
      lazy val parens: Parser[Int] = int.or(prefix("(").take(parens).skip(prefix(")")).map(_ + 1))
      succeeds(parens, "1)")(1, ")")
      succeeds(parens, "(((1)))")(4, "")
      fails(parens, "((1)")("an integer or )", "")
      fails(parens, "((a))")("an integer or an integer or an integer or (", "a))")
      def list: Parser[List[Int]] =
        prefix("[").take(int.map(List(_)).or(list).many(comma)).skip(prefix("]")).map(_.flatten)
      succeeds(list, "[1,[2,[3,4],5],[]]")(List(1, 2, 3, 4, 5), "")
    }

    "turn failures into values without consuming input" in {
      val ab = prefix("a").take(prefix("b"))
      succeeds(ab.option, "abc")(Some(()), "c")
      succeeds(ab.option, "acb")(None, "acb")
      succeeds(optional(ab), "abc")((), "c")
      succeeds(optional(ab), "acb")((), "acb")
      succeeds(not(ab), "acb")((), "acb")
      fails(not(ab), "abc")("not to succeed", "abc")
      succeeds(ab.option.zip(char), "acb")((None, 'a'), "cb")
      fails(ab.option.skip(comma), "abc")(",", "c")
    }
  }

  "Repetitions" should {
    "consume a trailing separator" in {
      succeeds(int.many(comma), "1,2,")(List(1, 2), "")
      succeeds(int.many(comma), "1,2,a")(List(1, 2), "a")
      succeeds(int.many(zeroOrMoreSpaces), "1 2 \n a")(List(1, 2), "a")
    }

    "stop at a missing separator" in {
      succeeds(char.many(comma), "abc")(List('a'), "bc")
      succeeds(char.many(comma), "a,bcd")(List('a', 'b'), "cd")
      fails(char.many(comma, minimum = 2), "abc")("minimum of 2 elements", "bc")
    }

    "restart after the last separator if an element fails" in {
      val pair = int.skip(prefix(":")).zip(int)
      succeeds(pair.many(comma), "1:2,3:4,5;6")(List((1, 2), (3, 4)), "5;6")
      succeeds(pair.many(comma), "1;2")(Nil, "1;2")
      succeeds(pair.many(), "1:23:4")(List((1, 23)), ":4")
      succeeds(char.many(), "")(Nil, "")
      succeeds(char.many(), "abc")(List('a', 'b', 'c'), "")
    }

    "terminate if no input is consumed" in {
      succeeds(always(1).many(), "a")(List(1), "a")
      succeeds(zeroOrMoreSpaces.many(), "  a")(List(()), "a")
      succeeds(rest.many(), "a")(List("a"), "")
      succeeds(rest.many(), "")(List(""), "")
      fails(always(1).many(minimum = 2), "a")("minimum of 2 elements", "a")
      fails(always(1).all(), "a")("end of input", "a")
      fails(zeroOrMoreSpaces.all(), " a")("end of input", "a")
    }

    "accept empty elements as long as separators consume input" in {
      succeeds(int.option.many(comma), "1,,2,a")(List(Some(1), None, Some(2), None), "a")
      succeeds(int.option.all(comma), "1,,2")(List(Some(1), None, Some(2)), "")
      fails(int.option.all(comma), "1,,a")("separator: ,", "a")
    }

    "apply the terminator after the elements" in {
      val p = int.many(comma, prefix(";"), minimum = 2)
      succeeds(p, "1,2;3")(List(1, 2), "3")
      succeeds(p, "1,2,;3")(List(1, 2), "3")
      fails(p, "1,2")("terminator: ;", "")
      fails(p, "1,2.")("terminator: ;", ".")
      fails(p, "1.")("terminator: ;", ".")
      fails(p, "1;")("minimum of 2 elements", "")
      fails(prefix("<").take(p), "<1,;a")("minimum of 2 elements", "a")
      fails(prefix("<").take(p), "<a;")("terminator: ;", "a;")
    }

    "parse everything or nothing" in {
      val p = int.all(comma)
      succeeds(p, "")(Nil, "")
      succeeds(p, "1,-2,+3")(List(1, -2, 3), "")
      fails(p, "1,2,")("an integer", "")
      fails(p, ",1")("an integer", ",1")
      fails(p, "1 2")("separator: ,", " 2")
      fails(prefix("<").take(p), "<1;")("separator: ,", ";")
      succeeds(char.all(), "abc")(List('a', 'b', 'c'), "")
      fails(char.all(comma.or(newline)), "a;b")("separator: , or newline", ";b")
      succeeds(rest.all(), "abc")(List("abc"), "")
    }
  }

  "Custom parsers" should {
    val upper: Parser[String] = Parser { str =>
      val (upper, rest) = str.span(_.isUpper)
      if (upper.isEmpty) (Left(ParsingError("upper case", str)), str) else (Right(upper), rest)
    }

    "see the remaining input" in {
      succeeds(upper, "ABc")("AB", "c")
      fails(upper, "abc")("upper case", "abc")
      succeeds(int.skip(comma).zip(upper).zip(char), "1,ABc")(((1, "AB"), 'c'), "")
      fails(int.skip(comma).zip(upper), "1,abc")("upper case", "abc")
    }

    "be composable like all others" in {
      succeeds(upper.many(comma), "A,BC,d")(List("A", "BC"), "d")
      succeeds(upper.skip(comma).or(upper), "ABc")("AB", "c")
      fails(upper.skip(comma).or(int.map(_.toString)), "ABc")(", or an integer", "ABc")
      succeeds(upper.option.zip(upper.skip(comma).option).zip(char), "ABc")(((Some("AB"), None), 'c'), "")
      succeeds(upper.skip(comma).option.zip(upper), "ABc")((None, "AB"), "c")
      succeeds(not(skipFirst(upper.skip(comma))).take(upper), "ABc")("AB", "c")
    }

    "leave the whole input if they fail" in
      fails(Parser[Int](str => (Left(ParsingError("x", str.drop(1))), str.drop(2))), "abc")("x", "bc")

    "be free to replace the rest" in {
      val unescape = Parser(str => (Right(()), str.replace("&lt;", "<")))
      val tag      = unescape.take(prefix("<")).take(prefixTo(">"))
      succeeds(tag, "&lt;a>&lt;")("a", "<")
      fails(tag.skip(end), "&lt;a>&lt;")("end of input", "<")
      succeeds(tag.skip(end).or(rest), "&lt;a>&lt;")("&lt;a>&lt;", "")
      succeeds(tag.skip(end).option.zip(rest), "&lt;a>&lt;")((None, "&lt;a>&lt;"), "")
      succeeds(tag.many(), "&lt;a>&lt;b>&lt;c")(List("a", "b"), "<c")
    }
  }

  "A parser" should {
    "be usable as a function" in
      assert(List("1", "2").map(int.parse) == List((Right(1), ""), (Right(2), "")))

    "be reusable and thread safe" in {
      val ids  = (1 to 50).map(i => s"id$i;").toList
      val p    = oneOf(ids.map(literal)).many(zeroOrMoreSpaces).zip(int).skip(comma).take(int).take(char.option)
      val pool = Executors.newFixedThreadPool(8)
      val runs = List.fill[Callable[Boolean]](64) { () =>
        (1 to 50).forall(i => p.parse(s"${ids.mkString(" ")}$i,2") == (Right((ids, i, 2, None)), ""))
      }
      try assert(pool.invokeAll(runs.asJava).asScala.forall(_.get()))
      finally pool.shutdown()
    }
  }

  "A parsing error" should {
    "describe what was expected and found" in {
      val e = ParsingError("a", "b\nc")
      assert(e.getMessage == "\nParsing error:\n\nExpected:\na\n\nFound:\nb\nc")
      assert(ParsingError("a", "| b |\n  | c |").getMessage.endsWith("Found:\n| b |\n  | c |"))
      assert(e.getLocalizedMessage == e.getMessage)
      assert(e.getStackTrace.isEmpty)
    }
  }
}
