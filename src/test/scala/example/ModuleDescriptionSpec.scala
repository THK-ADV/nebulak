package example

import org.scalatest.wordspec.AnyWordSpec
import parser.ParserAssertions

class ModuleDescriptionSpec extends AnyWordSpec with ParserAssertions {

  private val people = List("abe", "ald", "aldo", "dobrynin", "kohls", "leonhardt")
  private val parser = ModuleDescription.parser(people)

  private val module = ModuleDescription(
    "00895144-30e4-4bd2-b800-bb706686d950",
    "Algorithmik & Künstliche Intelligenz",
    7.5,
    1,
    List("ald"),
    List("aldo", "ald", "abe"),
    (36, 0, 18, 120),
    List(("inf1.foo", List(3), true), ("mi4", Nil, true), ("wi1", List(3, 5), false)),
    Some((4, 20)),
    List(
      ("Programmieren lernen", "Learn to code"),
      ("- Klassen\n- Vererbung\n\n| a | b |\n|---|---|", "- Classes\n- Inheritance"),
      ("Folien, Whiteboard", ""),
      ("Programmieren lernen mit Kotlin. Kohls, Dobrynin, Leonhardt", "see German"),
      ("", "nothing")
    )
  )

  private val text =
    """---v1.0s
      #id: 00895144-30e4-4bd2-b800-bb706686d950
      #title: Algorithmik & Künstliche Intelligenz
      #ects: 7.5
      #duration: 1
      #management: person.ald
      #lecturers:
      #  - person.aldo
      #  - person.ald
      #  - person.abe
      #workload:
      #  lecture: 36
      #  seminar: 0
      #  practical: 18
      #  project_work: 120
      #po:
      #  - study_program: inf1.foo
      #    recommended_semester: 3
      #    mandatory: true
      #  - study_program: mi4
      #    mandatory: true
      #  - study_program: wi1
      #    recommended_semester:
      #      - 3
      #      - 5
      #    mandatory: false
      #participants:
      #  min: 4
      #  max: 20
      #---
      #
      ### (de) Angestrebte Lernergebnisse:
      #
      #Programmieren lernen
      #
      ### (en) Learning Outcome:
      #
      #Learn to code
      #
      ### (de) Modulinhalte:
      #
      #- Klassen
      #- Vererbung
      #
      #| a | b |
      #|---|---|
      #
      ### (en) Module Content:
      #
      #- Classes
      #- Inheritance
      #
      ### (de) Lehr- und Lernmethoden (Medienformen):
      #
      #Folien, Whiteboard
      #
      ### (en) Teaching and Learning Methods:
      #
      ### (de) Empfohlene Literatur:
      #
      #Programmieren lernen mit Kotlin. Kohls, Dobrynin, Leonhardt
      #
      ### (en) Recommended Reading:
      #
      #see German
      #
      ### (de) Besonderheiten:
      #
      ### (en) Particularities:
      #
      #nothing
      #""".stripMargin('#')

  private def print(module: ModuleDescription) =
    ModuleDescription.printer.print(module, new StringBuilder).map(_.toString)

  "A module description" should {
    "be parsed" in succeeds(parser, text)(module, "")

    "be printed" in assert(print(module) == Right(text))

    "survive a round trip" in {
      val other = module.copy(management = List("abe", "kohls"), pos = module.pos.take(1), participants = None)
      assert(print(other).map(parser.parse) == Right((Right(other), "")))
    }

    "report where it is malformed" in {
      def broken(target: String, replacement: String)(expected: String, foundAt: String) = {
        val input = text.replace(target, replacement)
        fails(parser, input)(expected, input.substring(input.indexOf(foundAt)))
      }
      val persons = people.sorted.reverse.map(p => s"person.$p").mkString(" or ")
      broken("title", "titel")("title:", "titel")
      broken("7.5", "x")("a double", "x\n")
      broken("36", "-1")("int to be positive", "\n  seminar")
      broken("person.ald\n", "person.?\n")(s"$persons or minimum of 1 elements", "person.?")
      broken("mandatory: true", "mandatory: ?")("---", "- study_program: inf1")
      broken("max: 20\n---", "max: 20")("---", "## (de) Angestrebte")
      broken("(en) Recommended", "(fr) Recommended")("Recommended Reading:\n", "Particularities")
    }
  }
}
