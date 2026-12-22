package parser

import org.scalatest.wordspec.AnyWordSpec
import parser.Parser._
import parser.ParserOps._

class ParserOpsSpec extends AnyWordSpec with ParserAssertions {

  private val p2  = char.zip(char)
  private val p3  = p2.take(char)
  private val p4  = p3.take(char)
  private val p5  = p4.take(char)
  private val p6  = p5.take(char)
  private val p7  = p6.take(char)
  private val p8  = p7.take(char)
  private val p9  = p8.take(char)
  private val p10 = p9.take(char)
  private val p11 = p10.take(char)
  private val p12 = p11.take(char)
  private val p13 = p12.take(char)
  private val p14 = p13.take(char)
  private val p15 = p14.take(char)
  private val p16 = p15.take(char)
  private val p17 = p16.take(char)
  private val p18 = p17.take(char)

  "take" should {
    "append each result to the tuple" in {
      succeeds(p3, "abcz")(('a', 'b', 'c'), "z")
      succeeds(p4, "abcdz")(('a', 'b', 'c', 'd'), "z")
      succeeds(p5, "abcdez")(('a', 'b', 'c', 'd', 'e'), "z")
      succeeds(p6, "abcdefz")(('a', 'b', 'c', 'd', 'e', 'f'), "z")
      succeeds(p7, "abcdefgz")(('a', 'b', 'c', 'd', 'e', 'f', 'g'), "z")
      succeeds(p8, "abcdefghz")(('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h'), "z")
      succeeds(p9, "abcdefghiz")(('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i'), "z")
      succeeds(p10, "abcdefghijz")(('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j'), "z")
      succeeds(p11, "abcdefghijkz")(('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k'), "z")
      succeeds(p12, "abcdefghijklz")(('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l'), "z")
      succeeds(p13, "abcdefghijklmz")(('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm'), "z")
      succeeds(p14, "abcdefghijklmnz")(('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n'), "z")
      succeeds(p15, "abcdefghijklmnoz")(
        ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n', 'o'),
        "z"
      )
      succeeds(p16, "abcdefghijklmnopz")(
        ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n', 'o', 'p'),
        "z"
      )
      succeeds(p17, "abcdefghijklmnopqz")(
        ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n', 'o', 'p', 'q'),
        "z"
      )
      succeeds(p18, "abcdefghijklmnopqrz")(
        ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n', 'o', 'p', 'q', 'r'),
        "z"
      )
    }

    "append to tuples of any origin" in {
      val input                               = "abcdefghijklmnopqrz"
      def same[A](p: Parser[A], q: Parser[A]) = assert(p.parse(input) == q.parse(input))
      same(p2.map(identity).take(char), p3)
      same(p3.map(identity).take(char), p4)
      same(p4.map(identity).take(char), p5)
      same(p5.map(identity).take(char), p6)
      same(p6.map(identity).take(char), p7)
      same(p7.map(identity).take(char), p8)
      same(p8.map(identity).take(char), p9)
      same(p9.map(identity).take(char), p10)
      same(p10.map(identity).take(char), p11)
      same(p11.map(identity).take(char), p12)
      same(p12.map(identity).take(char), p13)
      same(p13.map(identity).take(char), p14)
      same(p14.map(identity).take(char), p15)
      same(p15.map(identity).take(char), p16)
      same(p16.map(identity).take(char), p17)
      same(p17.map(identity).take(char), p18)
      same(prefix("").take(p2).take(char), p3)
      same(always(()).take(p2.skip(always(1))).take(char), p3)
      same(p2.or(p2).skip(prefix("")).take(char).skip(prefix("")), p3)
    }

    "keep nested tuples" in {
      succeeds(p2.zip(char), "abcd")((('a', 'b'), 'c'), "d")
      succeeds(p2.zip(p2), "abcd")((('a', 'b'), ('c', 'd')), "")
      succeeds(p2.take(p2), "abcd")(('a', 'b', ('c', 'd')), "")
      succeeds(p2.zip(char).take(char), "abcd")((('a', 'b'), 'c', 'd'), "")
      succeeds(char.zip(p2).take(char), "abcd")(('a', ('b', 'c'), 'd'), "")
      succeeds(prefix("a").take(p2), "abcd")(('b', 'c'), "d")
    }

    "ignore skipped results in between" in {
      val p = char.skip(char).zip(char).skip(char).take(char).skip(char.zip(char)).take(char)
      succeeds(p, "a,b,c,;d.")(('a', 'b', 'c', 'd'), ".")
    }

    "fail where the first parser failed" in {
      (0 until 18).foreach(n => fails(p18, "abcdefghijklmnopqr".take(n))("a char", ""))
      fails(p3.take(int).take(char), "abcd")("an integer", "d")
    }
  }
}
