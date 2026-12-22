package printer

import org.scalatest.wordspec.AnyWordSpec
import printer.Printer._
import printer.PrinterOps._

class PrinterOpsSpec extends AnyWordSpec with PrinterAssertions {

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

  private val t2  = ('a', 'b')
  private val t3  = ('a', 'b', 'c')
  private val t4  = ('a', 'b', 'c', 'd')
  private val t5  = ('a', 'b', 'c', 'd', 'e')
  private val t6  = ('a', 'b', 'c', 'd', 'e', 'f')
  private val t7  = ('a', 'b', 'c', 'd', 'e', 'f', 'g')
  private val t8  = ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h')
  private val t9  = ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i')
  private val t10 = ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j')
  private val t11 = ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k')
  private val t12 = ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l')
  private val t13 = ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm')
  private val t14 = ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n')
  private val t15 = ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n', 'o')
  private val t16 = ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n', 'o', 'p')
  private val t17 = ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n', 'o', 'p', 'q')
  private val t18 = ('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n', 'o', 'p', 'q', 'r')

  "take" should {
    "print each element of the tuple" in {
      prints(p3, t3)("abc")
      prints(p4, t4)("abcd")
      prints(p5, t5)("abcde")
      prints(p6, t6)("abcdef")
      prints(p7, t7)("abcdefg")
      prints(p8, t8)("abcdefgh")
      prints(p9, t9)("abcdefghi")
      prints(p10, t10)("abcdefghij")
      prints(p11, t11)("abcdefghijk")
      prints(p12, t12)("abcdefghijkl")
      prints(p13, t13)("abcdefghijklm")
      prints(p14, t14)("abcdefghijklmn")
      prints(p15, t15)("abcdefghijklmno")
      prints(p16, t16)("abcdefghijklmnop")
      prints(p17, t17)("abcdefghijklmnopq")
      prints(p18, t18)("abcdefghijklmnopqr")
    }

    "print to tuple printers of any origin" in {
      prints(p2.contraMapSuccess[(Char, Char)](identity).take(char), t3)("abc")
      prints(p3.contraMapSuccess[(Char, Char, Char)](identity).take(char), t4)("abcd")
      prints(p4.contraMapSuccess[(Char, Char, Char, Char)](identity).take(char), t5)("abcde")
      prints(p5.repeat(1).take(char), t6)("abcdef")
      prints(p6.repeat(1).take(char), t7)("abcdefg")
      prints(p7.repeat(1).take(char), t8)("abcdefgh")
      prints(p8.repeat(1).take(char), t9)("abcdefghi")
      prints(p9.repeat(1).take(char), t10)("abcdefghij")
      prints(p10.repeat(1).take(char), t11)("abcdefghijk")
      prints(p11.repeat(1).take(char), t12)("abcdefghijkl")
      prints(p12.repeat(1).take(char), t13)("abcdefghijklm")
      prints(p13.repeat(1).take(char), t14)("abcdefghijklmn")
      prints(p14.repeat(1).take(char), t15)("abcdefghijklmno")
      prints(p15.repeat(1).take(char), t16)("abcdefghijklmnop")
      prints(p16.repeat(1).take(char), t17)("abcdefghijklmnopq")
      prints(p17.repeat(1).take(char), t18)("abcdefghijklmnopqr")
      prints(prefix("(").take(p2).take(char).skip(prefix(")")), t3)("(abc)")
      prints(p2.repeat(2).take(char), t3)("ababc")
    }

    "keep nested tuples" in {
      prints(p2.zip(char), (t2, 'c'))("abc")
      prints(p2.take(p2), ('a', 'b', t2))("abab")
      prints(p2.zip(char).take(char), (t2, 'c', 'd'))("abcd")
      prints(char.zip(p2).take(char), ('c', t2, 'd'))("cabd")
    }

    "print skipped printers in between" in {
      val comma = prefix(",")
      prints(char.skip(comma).zip(char).skip(comma).take(char).skip(comma.skip(comma)).take(char), t4)("a,b,c,,d")
    }

    "fail where the first printer failed" in {
      fails(p2.take(literal("x")).take(char), ('a', 'b', "c", 'd'))("x", "c")
    }
  }
}
