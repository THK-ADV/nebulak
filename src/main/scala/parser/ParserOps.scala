package parser

object ParserOps {

  /** Parser after a Unit parser: run p1 (discard result), then p2 and take p2's result. */
  final implicit class P0[A <: Unit](private val p1: Parser[A]) extends AnyVal {
    def take[B](p2: Parser[B]): Parser[B] = Take0(p1, p2)
  }

  final implicit class P2[A, B](private val p1: Parser[(A, B)]) extends AnyVal {
    def take[C](p2: Parser[C]): Parser[(A, B, C)] = Take(p1, 2, p2)
  }

  final implicit class P3[A, B, C](private val p1: Parser[(A, B, C)]) extends AnyVal {
    def take[D](p2: Parser[D]): Parser[(A, B, C, D)] = Take(p1, 3, p2)
  }

  final implicit class P4[A, B, C, D](private val p1: Parser[(A, B, C, D)]) extends AnyVal {
    def take[E](p2: Parser[E]): Parser[(A, B, C, D, E)] = Take(p1, 4, p2)
  }

  final implicit class P5[A, B, C, D, E](private val p1: Parser[(A, B, C, D, E)]) extends AnyVal {
    def take[F](p2: Parser[F]): Parser[(A, B, C, D, E, F)] = Take(p1, 5, p2)
  }

  final implicit class P6[A, B, C, D, E, F](private val p1: Parser[(A, B, C, D, E, F)]) extends AnyVal {
    def take[G](p2: Parser[G]): Parser[(A, B, C, D, E, F, G)] = Take(p1, 6, p2)
  }

  final implicit class P7[A, B, C, D, E, F, G](private val p1: Parser[(A, B, C, D, E, F, G)]) extends AnyVal {
    def take[H](p2: Parser[H]): Parser[(A, B, C, D, E, F, G, H)] = Take(p1, 7, p2)
  }

  final implicit class P8[A, B, C, D, E, F, G, H](private val p1: Parser[(A, B, C, D, E, F, G, H)]) extends AnyVal {
    def take[I](p2: Parser[I]): Parser[(A, B, C, D, E, F, G, H, I)] = Take(p1, 8, p2)
  }

  final implicit class P9[A, B, C, D, E, F, G, H, I](private val p1: Parser[(A, B, C, D, E, F, G, H, I)])
      extends AnyVal {
    def take[J](p2: Parser[J]): Parser[(A, B, C, D, E, F, G, H, I, J)] = Take(p1, 9, p2)
  }

  final implicit class P10[A, B, C, D, E, F, G, H, I, J](private val p1: Parser[(A, B, C, D, E, F, G, H, I, J)])
      extends AnyVal {
    def take[K](p2: Parser[K]): Parser[(A, B, C, D, E, F, G, H, I, J, K)] = Take(p1, 10, p2)
  }

  final implicit class P11[A, B, C, D, E, F, G, H, I, J, K](private val p1: Parser[(A, B, C, D, E, F, G, H, I, J, K)])
      extends AnyVal {
    def take[L](p2: Parser[L]): Parser[(A, B, C, D, E, F, G, H, I, J, K, L)] = Take(p1, 11, p2)
  }

  final implicit class P12[A, B, C, D, E, F, G, H, I, J, K, L](
      private val p1: Parser[(A, B, C, D, E, F, G, H, I, J, K, L)]
  ) extends AnyVal {
    def take[M](p2: Parser[M]): Parser[(A, B, C, D, E, F, G, H, I, J, K, L, M)] = Take(p1, 12, p2)
  }

  final implicit class P13[A, B, C, D, E, F, G, H, I, J, K, L, M](
      private val p1: Parser[(A, B, C, D, E, F, G, H, I, J, K, L, M)]
  ) extends AnyVal {
    def take[N](p2: Parser[N]): Parser[(A, B, C, D, E, F, G, H, I, J, K, L, M, N)] = Take(p1, 13, p2)
  }

  final implicit class P14[A, B, C, D, E, F, G, H, I, J, K, L, M, N](
      private val p1: Parser[(A, B, C, D, E, F, G, H, I, J, K, L, M, N)]
  ) extends AnyVal {
    def take[O](p2: Parser[O]): Parser[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O)] = Take(p1, 14, p2)
  }

  final implicit class P15[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O](
      private val p1: Parser[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O)]
  ) extends AnyVal {
    def take[P](p2: Parser[P]): Parser[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P)] = Take(p1, 15, p2)
  }

  final implicit class P16[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P](
      private val p1: Parser[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P)]
  ) extends AnyVal {
    def take[Q](p2: Parser[Q]): Parser[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q)] = Take(p1, 16, p2)
  }

  final implicit class P17[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q](
      private val p1: Parser[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q)]
  ) extends AnyVal {
    def take[R](p2: Parser[R]): Parser[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R)] =
      Take(p1, 17, p2)
  }
}
