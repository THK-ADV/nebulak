package bench

import example.ModuleDescription

/** A module description of typical size, which references a few out of 300 people. */
object Fixture {

  val people: Seq[String] = (0 until 300).map(i => Integer.toString((i * 7919L % 100000 + 100000).toInt, 36))

  private def paragraphs(n: Int) =
    List.fill(n)("Studierende können ein Problem analysieren, modellieren und *strukturiert* lösen.\n- Punkt").mkString("\n\n")

  val module: ModuleDescription = ModuleDescription(
    id = "00895144-30e4-4bd2-b800-bb706686d950",
    title = "Algorithmen und Datenstrukturen",
    ects = 7.5,
    duration = 1,
    management = List(people(17)),
    lecturers = List(people(17), people(111), people(230)),
    workload = (36, 0, 18, 120),
    pos = List("inf1", "inf2.se", "wi1", "mi4", "itm2", "coco1").map(po => (po, List(1, 3), true)),
    participants = Some((4, 20)),
    content = List.tabulate(5)(i => (paragraphs(i + 1), paragraphs(i + 1)))
  )

  val text: String = ModuleDescription.printer.print(module, new StringBuilder).fold(throw _, _.toString)

  val ints: List[Int] = List.tabulate(1000)(_ * 37)
}
