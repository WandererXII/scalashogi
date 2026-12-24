package shogi
package format
package csa

import java.time.Duration
import scala.util.parsing.combinator._

import cats.data.Validated
import cats.data.Validated.invalid
import cats.data.Validated.valid
import cats.implicits._

import shogi.variant.Standard

// https://gist.github.com/Marken-Foo/b1047990ee0c65537582ebe591e2b6d7
object CsaParser {

  // Helper strings for regex, so we don't have to repeat ourselves that much
  private[csa] val colorsS     = """\+|-"""
  private[csa] val squareS     = """[1-9][1-9]"""
  private[csa] val dropOriginS = """00"""
  private[csa] val piecesS     = """OU|HI|RY|KA|UM|KI|GI|NG|KE|NK|KY|NY|FU|TO"""
  private[csa] val handPiecesS = """HI|KA|KI|GI|KE|KY|FU"""

  private[csa] val moveOrDropRegex =
    raw"""($colorsS)?($squareS|$dropOriginS)($squareS)($piecesS)""".r

  final private[csa] case class StrStep(
      step: String,
      comments: List[String],
      timeSpent: Option[Duration] = None,
  )

  def full(csa: String): Validated[String, ParsedNotation] =
    try {
      val preprocessed = augmentString(cleanCsa(csa)).linesIterator
        .collect {
          case l if !l.trim.startsWith("'") => splitStatements(l).trim
          case l                            => l.trim // try to keep ',' in comments
        }
        .filterNot(l =>
          l.isEmpty || l == "'" || l.startsWith("V"),
        ) // remove empty comments and version
        .mkString("\n")
      for {
        splitted <- splitHeaderAndSteps(preprocessed)
        (headerStr, stepsStr) = splitted
        splitted3 <- splitMetaAndBoard(headerStr)
        (metaStr, boardStr) = splitted3
        preTags     <- TagParser(metaStr)
        parsedSteps <- StepsParser(stepsStr)
        (strSteps, terminationOption) = parsedSteps
        init     <- getComments(headerStr)
        position <- CsaParserHelper.parsePosition(boardStr)
        variant     = position.variant
        initialSfen = position.toSfen.some.filterNot(_.truncate == variant.initialSfen.truncate)
        tags        = createTags(preTags, position.color, strSteps.size, terminationOption)
        parsedSteps <- objSteps(strSteps)
      } yield ParsedNotation(parsedSteps, initialSfen, variant, init, tags)
    } catch {
      case _: StackOverflowError =>
        invalid("Cannot parse CSA: parser stack limit exceeded")
    }

  private[csa] def objSteps(strSteps: List[StrStep]): Validated[String, ParsedSteps] = {
    strSteps.map { case StrStep(stepStr, comments, timeSpent) =>
      (
        StepParser(stepStr) map { s =>
          s withComments comments withTimeSpent timeSpent
        }
      ): Validated[String, ParsedStep]
    }.sequence map { ParsedSteps.apply(_) }
  }

  private[csa] def createTags(
      tags: Tags,
      color: Color,
      nbSteps: Int,
      stepTermTag: Option[Tag],
  ): Tags = {
    val termTag =
      (tags(_.Termination) orElse stepTermTag.map(_.value)).map(t => Tag(_.Termination, t))
    val resultTag = CsaParserHelper
      .createResult(
        termTag,
        Color.fromSente((nbSteps + { if (color.gote) 1 else 0 }) % 2 == 0),
      )

    List[Option[Tag]](resultTag, termTag).flatten.foldLeft(tags)(_ + _)
  }

  private[csa] trait Logging { self: Parsers =>
    protected val loggingEnabled =
      false
    protected def as[T](msg: String)(p: => Parser[T]): Parser[T] =
      if (loggingEnabled) log(p)(msg) else p
  }

  private[csa] object StepsParser extends RegexParsers with Logging {

    override val whiteSpace = fieldSeparator

    def apply(csaSteps: String): Validated[String, (List[StrStep], Option[Tag])] = {
      parseAll(strSteps, csaSteps) match {
        case Success((steps, termination), _) =>
          valid(
            (
              steps,
              termination map { r =>
                Tag(_.Termination, r)
              },
            ),
          )
        case err => invalid("Cannot parse moves/drops: %s\n%s".format(err.toString, csaSteps))
      }
    }

    def strSteps: Parser[(List[StrStep], Option[String])] =
      as("steps") {
        (strStep *) ~ (termination *) ~ (commentary *) ^^ { case parsedSteps ~ term ~ coms =>
          (updateLastComments(parsedSteps, cleanComments(coms)), term.headOption)
        }
      }

    def strStep: Parser[StrStep] =
      as("step") {
        (commentary *) ~>
          (moveOrDropRegex ~ rep(commentary) ~ opt(clock) ~ rep(commentary)) <~
          (stepExtras *) ^^ { case step ~ beforeClock ~ clk ~ afterClock =>
            StrStep(step, cleanComments(beforeClock ::: afterClock), clk.flatten)
          }
      }

    private val clockSecondsRegex = """(\d++)""".r

    private def readDuration(seconds: String): Option[Duration] =
      seconds.toLongOption.filter(_ <= Long.MaxValue / 1000).map(s => Duration.ofMillis(s * 1000))

    private def parseClock(str: String): Option[Duration] = {
      str match {
        case clockSecondsRegex(seconds) => readDuration(seconds)
        case _                          => None
      }
    }

    private def updateLastComments(steps: List[StrStep], comments: List[String]): List[StrStep] = {
      val index = steps.size - 1
      (steps lift index).fold(steps) { step =>
        steps.updated(index, step.copy(comments = step.comments ::: comments))
      }
    }

    def clock: Parser[Option[Duration]] =
      as("clock") {
        """T""".r ~>
          clockSecondsRegex >> { spent =>
            parseClock(spent) match {
              case Some(centis) => success(Some(centis))
              case None         => failure("Clock duration exceeds the supported millisecond range")
            }
          }
      }

    def stepExtras: Parser[Unit] =
      as("stepExtras") {
        commentary.^^^(())
      }

    def commentary: Parser[String] =
      as("commentary") {
        """'""" ~> """.+""".r
      }

    def termination: Parser[String] =
      as("termination") {
        "%" ~> termValue ~ opt(clock) ^^ { case term ~ _ =>
          term
        }
      }

    // Any ending is accepted, so an unknown one doesn't discard the moves,
    // CsaParserHelper.createResult decides which endings have a result
    val termValue: Parser[String] = """[+-]?\w+""".r
  }

  private[csa] object StepParser extends RegexParsers with Logging {

    val MoveRegex =
      raw"""^(?:${colorsS})?($squareS)($squareS)($piecesS)""".r
    val DropRegex = raw"""^(?:${colorsS})?(?:$dropOriginS)($squareS)($handPiecesS)""".r

    override def skipWhitespace = false

    def apply(str: String): Validated[String, ParsedStep] = {
      str match {
        case MoveRegex(origS, destS, roleS) => {
          for {
            role <- CsaUtils.toRole(roleS) toValid s"Unknown role in move: $str"
            _    <-
              if (Standard.allRoles contains role) valid(role)
              else invalid(s"$role not supported in standard shogi")
            dest <- CsaUtils.parseCsaSquare(
              destS,
            ) toValid s"Cannot parse destination square in move: $str"
            orig <- CsaUtils.parseCsaSquare(
              origS,
            ) toValid s"Cannot parse origin square in move: $str"
          } yield CsaMove(
            dest = dest,
            role = role,
            orig = orig,
            metas = Metas(
              comments = Nil,
              glyphs = Glyphs.empty,
              variations = Nil,
              timeSpent = None,
              timeTotal = None,
            ),
          )
        }
        case DropRegex(destS, roleS) =>
          for {
            roleBase <- CsaUtils.toRole(roleS) toValid s"Unknown role in drop: $str"
            role     <- Standard.handRoles.find(
              _ == roleBase,
            ) toValid s"$roleBase can't be dropped in standard shogi"
            square <- CsaUtils.parseCsaSquare(
              destS,
            ) toValid s"Cannot parse destination square in drop: $str"
          } yield Drop(
            role = role,
            square = square,
            metas = Metas(
              comments = Nil,
              glyphs = Glyphs.empty,
              variations = Nil,
              timeSpent = None,
              timeTotal = None,
            ),
          )
        case _ => invalid("Cannot parse move/drop: %s\n".format(str))
      }
    }
  }

  private[csa] object TagParser extends RegexParsers with Logging {

    // Each line is parsed on its own, so an unparsable line doesn't swallow the tags after it
    def apply(csa: String): Validated[String, Tags] =
      valid(
        Tags(
          augmentString(csa).linesIterator.toList
            .flatMap(line => parseAll(tags, line.trim).map(Option(_)).getOrElse(None))
            .filter(_.value.nonEmpty),
        ),
      )

    def tags: Parser[Tag] = tag | playerTag

    def tag: Parser[Tag] =
      "$" ~>
        """\w+""".r ~ """:.*""".r ^^ { case name ~ value =>
          Tag(normalizeCsaName(name), value.drop(1).dropWhile(_.isWhitespace))
        }

    def playerTag: Parser[Tag] =
      """N""" ~>
        """[\+|-].*""".r ^^ { case line =>
          Tag(normalizeCsaName(line.slice(0, 1)), line.drop(1))
        }
  }

  private def cleanCsa(csa: String): String =
    csa
      .replace("‑", "-")
      .replace("–", "-")
      .replace('　', ' ')
      .replace("：", ":")
      .replace(s"\ufeff", "")

  private val headerRegex      = """(?:\$\w+:|N[+-]).*""".r
  private val positionRegex    = """PI(?:[1-9]{2}[A-Z]{2})*+|P[1-9+-].*|[+-]""".r
  private val terminationRegex = """%[+-]?\w+""".r

  // Within a header, only split before a recognizable statement. Unsigned
  // move-like text (e.g. "N-Gote, 7776FU") can be part of a player's name.
  private def splitStatements(line: String): String = {
    if (!line.contains(',')) return line
    val result   = new StringBuilder
    var inHeader = false
    line.split(",", -1).foreach { part =>
      val t      = part.trim
      val header = headerRegex.matches(t)
      val split  = !inHeader || header || positionRegex.matches(t) ||
        ((t.startsWith("+") || t.startsWith("-")) && moveOrDropRegex.matches(t)) ||
        terminationRegex.matches(t) || t.startsWith("'")
      if (result.nonEmpty) result.append(if (split) '\n' else ',')
      result.append(part)
      if (split) inHeader = header
    }
    result.result()
  }

  private def cleanComments(comments: List[String]) =
    comments.map(_.trim.take(2000)).filter(_.nonEmpty)

  private def normalizeCsaName(str: String): String =
    Tag.csaNameToTag.get(str).fold(str)(_.lowercase)

  private def getComments(csa: String): Validated[String, InitialPosition] =
    valid(
      InitialPosition(
        augmentString(csa).linesIterator
          .map(_.trim)
          .filter(_.startsWith("'"))
          .map(_.drop(1).trim)
          .toList,
      ),
    )

  private def splitHeaderAndSteps(csa: String): Validated[String, (String, String)] =
    augmentString(csa).linesIterator.map(_.trim).filter(_.nonEmpty) span { line =>
      val isStep = line.startsWith("%") || line.head.isDigit ||
        (line.length > 1 && (line.startsWith("+") || line.startsWith("-")))
      !isStep
    } match {
      case (headerLines, stepLines) => valid(headerLines.mkString("\n") -> stepLines.mkString("\n"))
    }

  private def splitMetaAndBoard(csa: String): Validated[String, (String, String)] =
    augmentString(csa).linesIterator
      .map(_.trim)
      .filter(l => l.nonEmpty && !l.startsWith("'")) partition { line =>
      !((line startsWith "P") || (line == "+") || (line == "-"))
    } match {
      case (metaLines, boardLines) => valid(metaLines.mkString("\n") -> boardLines.mkString("\n"))
    }
}
