package example

import parser.Parser
import parser.ParserOps
import printer.Printer

/** A cut-down version of the module descriptions of mocogi. Serves as a realistic grammar for tests and benchmarks. */
case class ModuleDescription(
    id: String,
    title: String,
    ects: Double,
    duration: Int,
    management: List[String],
    lecturers: List[String],
    workload: (Int, Int, Int, Int),
    pos: List[(String, List[Int], Boolean)],
    participants: Option[(Int, Int)],
    content: List[(String, String)]
)

object ModuleDescription {

  private val headings = List(
    "Angestrebte Lernergebnisse"            -> "Learning Outcome",
    "Modulinhalte"                          -> "Module Content",
    "Lehr- und Lernmethoden (Medienformen)" -> "Teaching and Learning Methods",
    "Empfohlene Literatur"                  -> "Recommended Reading",
    "Besonderheiten"                        -> "Particularities"
  )

  /** Accepts the given people only. Tries longer names first, as they may start with shorter ones. */
  def parser(people: Seq[String]): Parser[ModuleDescription] = {
    import Parser._
    import ParserOps._

    def key(key: String) = prefix(s"$key:").skip(zeroOrMoreSpaces)

    def positive(k: String) = key(k).take(int).flatMap(i => if (i >= 0) always(i) else never("int to be positive"))

    def oneOrMore[A](k: String, p: Parser[A]) = {
      val dashes = zeroOrMoreSpaces.skip(prefix("-")).skip(zeroOrMoreSpaces).take(p).many(minimum = 1)
      key(k).skip(optional(newline)).take(p.map(List(_)).or(dashes))
    }

    val line   = prefixTo("\n").or(rest).map(_.trim)
    val person = oneOf(people.sorted.reverse.map(p => literal(s"person.$p").skip(newline).map(_ => p)).toList)

    val workload = key("workload")
      .take(positive("lecture"))
      .skip(zeroOrMoreSpaces)
      .zip(positive("seminar"))
      .skip(zeroOrMoreSpaces)
      .take(positive("practical"))
      .skip(zeroOrMoreSpaces)
      .take(positive("project_work"))

    val pos = key("po")
      .take(
        key("- study_program")
          .take(line)
          .skip(zeroOrMoreSpaces)
          .zip(oneOrMore("recommended_semester", int).option.map(_.getOrElse(Nil)))
          .skip(zeroOrMoreSpaces)
          .take(key("mandatory").take(boolean))
          .many(zeroOrMoreSpaces)
      )

    val participants = key("participants").take(positive("min")).skip(zeroOrMoreSpaces).zip(positive("max"))

    val content = headings
      .zip(headings.tail.map(_ => prefixTo("\n## (de) ")) :+ rest)
      .map {
        case ((de, en), end) =>
          val german  = prefix(s"$de:\n").take(prefixTo("\n## (en) "))
          val english = prefix(s"$en:\n").take(end)
          german.zip(english).map((de, en) => (de.trim, en.trim))
      }
      .foldLeft(always(List.empty[(String, String)]))((all, p) => all.zip(p).map(_ :+ _))

    prefix("---v")
      .skip(double)
      .skip(prefix("s\n"))
      .take(key("id").take(line))
      .zip(key("title").take(line))
      .take(key("ects").take(double))
      .skip(zeroOrMoreSpaces)
      .take(positive("duration"))
      .skip(zeroOrMoreSpaces)
      .take(oneOrMore("management", person))
      .take(oneOrMore("lecturers", person))
      .take(workload)
      .skip(zeroOrMoreSpaces)
      .take(pos)
      .take(participants.option)
      .skip(zeroOrMoreSpaces)
      .skip(prefix("---"))
      .skip(prefix("\n\n## (de) "))
      .take(content)
      .map(ModuleDescription.apply.tupled)
  }

  def printer: Printer[ModuleDescription] = {
    import Printer._

    def entry(key: String, value: Any) = prefix(s"$key: $value").skip(newline)

    def indented(level: Int, key: String, value: Any) = whitespace.repeat(level).skip(entry(key, value))

    def oneOrMore(level: Int, key: String, values: List[Any]) = values match {
      case value :: Nil => entry(key, value)
      case values       =>
        prefix(s"$key:")
          .skip(newline)
          .skip(
            values
              .map(value => whitespace.repeat(level).skip(prefix(s"- $value")).skip(newline))
              .reduceLeft(_.skip(_))
          )
    }

    def text(language: String, heading: String, text: String) = {
      val header = prefix(s"## ($language) $heading:").skip(newline)
      if (text.isEmpty) header else header.skip(newline).skip(prefix(text)).skip(newline)
    }

    Printer {
      case (m, out) =>
        val (lecture, seminar, practical, projectWork) = m.workload
        prefix("---v")
          .skip(prefix("1.0s"))
          .skip(newline)
          .skip(entry("id", m.id))
          .skip(entry("title", m.title))
          .skip(entry("ects", m.ects))
          .skip(entry("duration", m.duration))
          .skip(oneOrMore(2, "management", m.management.map(p => s"person.$p")))
          .skip(oneOrMore(2, "lecturers", m.lecturers.map(p => s"person.$p")))
          .skip(prefix("workload:"))
          .skip(newline)
          .skip(indented(2, "lecture", lecture))
          .skip(indented(2, "seminar", seminar))
          .skip(indented(2, "practical", practical))
          .skip(indented(2, "project_work", projectWork))
          .skip(prefix("po:"))
          .skip(newline)
          .skip(
            m.pos
              .map {
                case (po, semester, mandatory) =>
                  indented(2, "- study_program", po)
                    .skipOpt(
                      Option.when(semester.nonEmpty)(
                        whitespace.repeat(4).skip(oneOrMore(6, "recommended_semester", semester))
                      )
                    )
                    .skip(indented(4, "mandatory", mandatory))
              }
              .reduceLeft(_.skip(_))
          )
          .skipOpt(m.participants.map {
            case (min, max) =>
              prefix("participants:").skip(newline).skip(indented(2, "min", min)).skip(indented(2, "max", max))
          })
          .skip(prefix("---"))
          .skip(newline)
          .skip(
            headings
              .zip(m.content)
              .map {
                case ((deHeading, enHeading), (de, en)) =>
                  newline.skip(text("de", deHeading, de)).skip(newline).skip(text("en", enHeading, en))
              }
              .reduceLeft(_.skip(_))
          )
          .print((), out)
    }
  }
}
