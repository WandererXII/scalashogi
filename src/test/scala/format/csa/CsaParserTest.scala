package shogi
package format
package csa

class CsaParserTest extends ShogiTest {

  import java.time.Duration

  import shogi.format.csa.CsaFixtures._

  val parser                 = CsaParser.full _
  def parseStep(str: String) = CsaParser.StepParser(str)

  "drop" in {
    parseStep("-0077FU") must beValid.like { case d: Drop =>
      d.role must_== Pawn
      d.square must_== Square.SQ7G
    }
  }

  "move" in {
    parseStep("5948OU") must beValid.like { case m: CsaMove =>
      m.dest must_== Square.SQ4H
      m.orig must_== Square.SQ5I
      m.role must_== King
    }
  }

  "basic" should {
    "accept standalone piece placements followed by a move" in {
      parser("P+59OU\nP-51OU\n+\n+5958OU") must beValid.like { case p =>
        p.initialSfen.map(_.truncate) must beSome(
          shogi.format.forsyth.Sfen("4k4/9/9/9/9/9/9/9/4K4 b -"),
        )
        p.parsedSteps.value must haveSize(1)
        p.parsedSteps.value.headOption must beSome.like { case m: CsaMove =>
          m.orig must_== Square.SQ5I
          m.dest must_== Square.SQ5H
          m.role must_== King
        }
      }
    }
    "accept an initial position without moves or termination" in {
      forall(List("+", "-")) { turn =>
        parser(s"PI\n$turn") must beValid.like { case p =>
          p.parsedSteps.value must beEmpty
          p.tags(_.Termination) must beNone
          p.tags(_.Result) must beNone
        }
      }
    }
    "preserve termination before the first move" in {
      forall(List(("+", "gote"), ("-", "sente"))) { case (turn, winner) =>
        parser(s"PI\n$turn\n%TORYO") must beValid.like { case p =>
          p.parsedSteps.value must beEmpty
          p.tags(_.Termination) must beSome("TORYO")
          p.tags(_.Result) must beSome(winner)
        }
      }
    }
    "reject malformed opening moves" in {
      forall(List("+7776ZZ", "-3334ZZ", "7776ZZ", "+7776FUextra", "+777FU")) { move =>
        forall(List("%TORYO", "+7776FU\n%TORYO")) { continuation =>
          parser(s"PI\n+\n$move\n$continuation") must beInvalid
        }
      }
    }
    "move" in {
      parser("PI,+5948OU") must beValid.like { case p =>
        p.parsedSteps.value.headOption must beSome.like { case m: CsaMove =>
          m.dest must_== Square.SQ4H
          m.orig must_== Square.SQ5I
          m.role must_== King
        }
      }
    }
    "drop" in {
      parser("PI,0077KI") must beValid.like { case p =>
        p.parsedSteps.value.headOption must beSome.like { case d: Drop =>
          d.role must_== Gold
          d.square must_== Square.SQ7G
        }
      }
    }
    "moves with numbers clock info" in {
      parser("""PI,
      +7776FU,T12
      -8384FU,T5
      """) must beValid.like { case p =>
        p.parsedSteps.value.lastOption must beSome.like { case m: CsaMove =>
          m.dest must_== Square.SQ8D
          m.orig must_== Square.SQ8C
          m.role must_== Pawn
          m.metas.timeSpent must beSome.like { case c: Duration =>
            c must_== Duration.ofMillis(5000L)
          }
        }
      }
    }
  }

  "clocks" should {
    "preserve representable whole seconds" in {
      forall(List(0L, 12L, Int.MaxValue.toLong / 100, 21474837L, Long.MaxValue / 1000)) { seconds =>
        parser(s"PI\n+\n+7776FU\nT$seconds") must beValid.like { case p =>
          p.parsedSteps.value.head.metas.timeSpent must beSome(
            Duration.ofMillis(seconds.toLong * 1000),
          )
        }
      }
    }
    "reject durations that overflow milliseconds" in {
      parser("PI\n+\n+7776FU\nT9223372036854776") must beInvalid
    }
    "reject durations beyond floating point range without throwing" in {
      parser(s"PI\n+\n+7776FU\nT${"9" * 310}") must beInvalid
    }
    "reject out-of-range termination clocks" in {
      forall(List("9223372036854776", "9" * 310)) { seconds =>
        parser(s"PI\n+\n+7776FU\n%TORYO\nT$seconds") must beInvalid
      }
    }
  }

  "tags" should {
    "ignore empty metadata without consuming the following tag" in {
      forall(List("\n", "\r\n")) { newline =>
        forall(List("", " \t")) { whitespace =>
          forall(List(("$EVENT:cup", Tag.Event, "cup"), ("N+Alice", Tag.Sente, "Alice"))) {
            case (nextTag, tagName, value) =>
              parser(s"$$SITE:$whitespace$newline$nextTag${newline}PI${newline}+") must beValid
                .like { case p =>
                  p.tags(_.Site) must beNone
                  p.tags(_ => tagName) must beSome(value)
                }
          }
        }
      }
    }
    "keep tags after an unparsable header line" in {
      forall(List("$START TIME:2020/01/01", "N", "$:nothing")) { junk =>
        parser(s"$$SITE:here\n$junk\n$$EVENT:cup\nN+Alice\nPI\n+") must beValid.like { case p =>
          p.tags(_.Site) must beSome("here")
          p.tags(_.Event) must beSome("cup")
          p.tags(_.Sente) must beSome("Alice")
        }
      }
    }
    "preserve drawn results" in {
      forall(List("JISHOGI", "SENNICHITE", "HIKIWAKE", "MAX_MOVES")) { termination =>
        parser(s"PI\n+\n+7776FU\n%$termination") must beValid.like { case p =>
          p.tags(_.Result) must beSome("draw")
          p.tags.resultColor must_== Some(None)
        }
      }
    }
    "keep moves when the game ends at the move limit" in {
      parser("PI\n+\n+7776FU\n-3334FU\n%MAX_MOVES") must beValid.like { case p =>
        p.parsedSteps.value must haveSize(2)
        p.tags(_.Termination) must beSome("MAX_MOVES")
      }
    }
    "keep moves after an unknown termination" in {
      parser("PI\n+\n+7776FU\n-3334FU\n%SOMETHING_NEW,T3") must beValid.like { case p =>
        p.parsedSteps.value must haveSize(2)
        p.tags(_.Termination) must beSome("SOMETHING_NEW")
        p.tags(_.Result) must beNone
      }
    }
    "split consecutive player headers on one line" in {
      parser("N+Alice,N-Bob\nPI\n+\n+7776FU") must beValid.like { case p =>
        p.tags(_.Sente) must beSome("Alice")
        p.tags(_.Gote) must beSome("Bob")
      }
    }
    "keep moves, clocks and termination after a header on the same line" in {
      parser("PI,+,$EVENT:Cup,+7776FU,T12,%TORYO") must beValid.like { case p =>
        p.tags(_.Event) must beSome("Cup")
        p.parsedSteps.value.map(_.metas.timeSpent) must_== List(Some(Duration.ofSeconds(12)))
        p.tags(_.Termination) must beSome("TORYO")
      }
    }
    "resume splitting after commas within header values" in {
      parser("$EVENT:Cup, final,$SITE:Tokyo, Japan,PI,-,%TORYO") must beValid.like { case p =>
        p.tags(_.Event) must beSome("Cup, final")
        p.tags(_.Site) must beSome("Tokyo, Japan")
        p.tags(_.Termination) must beSome("TORYO")
      }
    }
    "keep commas in header values" in {
      parser("""PI,$EVENT:Cup, 2nd round
        $SITE:Tokyo, final
        N+Sente, A
        N-Gote, 7776FU
        +
        +7776FU,T12
        -3334FU,T5,%TORYO
      """) must beValid.like { case p =>
        p.tags(_.Event) must beSome("Cup, 2nd round")
        p.tags(_.Site) must beSome("Tokyo, final")
        p.tags(_.Sente) must beSome("Sente, A")
        p.tags(_.Gote) must beSome("Gote, 7776FU")
        p.tags(_.Termination) must beSome("TORYO")
        p.parsedSteps.value.map(_.metas.timeSpent) must_==
          List(12L, 5L).map(s => Some(Duration.ofSeconds(s)))
      }
    }
    "not take commas in header values for the start of the moves" in {
      parser("$EVENT:Cup, 2nd round\nPI\n+\n+7776FU") must beValid.like { case p =>
        p.tags(_.Event) must beSome("Cup, 2nd round")
        p.parsedSteps.value must haveSize(1)
      }
    }
    "preserve standard CSA time-control tags" in {
      parser("$TIME_LIMIT:00:10+20\nPI\n+\n+7776FU") must beValid.like { case p =>
        p.tags(_.TimeControl) must beSome("00:10+20")
      }
    }
    "Sente illegal action awards Gote the win regardless of turn" in {
      forall(List("+7776FU", "+7776FU\n-3334FU")) { moves =>
        parser(s"PI\n+\n$moves\n%+ILLEGAL_ACTION") must beValid.like { case p =>
          p.tags(_.Result) must beSome("gote")
        }
      }
    }
    "Gote illegal action awards Sente the win regardless of turn" in {
      forall(List("+7776FU", "+7776FU\n-3334FU")) { moves =>
        parser(s"PI\n+\n$moves\n%-ILLEGAL_ACTION") must beValid.like { case p =>
          p.tags(_.Result) must beSome("sente")
        }
      }
    }
    "one tag" in {
      parser("""PI,$SITE:KAZUSA ARC
      -8384FU,T5""") must beValid.like { case p =>
        p.tags.value.size must_== 1
        p.tags.value must contain { (tag: Tag) =>
          tag.name == Tag.Site && tag.value == """KAZUSA ARC"""
        }
      }
    }
    "name tag" in {
      parser("""PI,N-Me
      -8384FU,T5""") must beValid.like { case p =>
        p.tags.value must contain { (tag: Tag) =>
          tag.name == Tag.Gote && tag.value == """Me"""
        }
      }
    }
    "multiple tags" in {
      parser("""
        PI
        N-Me
        $SITE:lishogi
        N+Also me
        -8384FU
      """) must beValid.like { case p =>
        p.tags.value must contain { (tag: Tag) =>
          tag.name == Tag.Gote && tag.value == """Me"""
        }
        p.tags.value must contain { (tag: Tag) =>
          tag.name == Tag.Sente && tag.value == """Also me"""
        }
        p.tags.value must contain { (tag: Tag) =>
          tag.name == Tag.Site && tag.value == """lishogi"""
        }
      }
    }
    "empty tag is ignored" in {
      parser("""PI
      N-
      -8384FU""") must beValid.like { case p =>
        p.tags.value must not(contain { (tag: Tag) =>
          tag.name == Tag.Gote
        })
      }
    }
    "empty tag with another nonempty tag" in {
      parser("""
        PI,
        N-
        N+NOPE
        -8384FU
      """) must beValid.like { case p =>
        p.tags.value must contain { (tag: Tag) =>
          tag.name == Tag.Sente && tag.value == """NOPE"""
        }
      }
    }
  }

  "comments" should {
    "preserve comments before and after a move's clock" in {
      forall(List("\n", "\r\n")) { newline =>
        forall(List("+7776FU", "+0055FU")) { move =>
          forall(List("", "\n-3334FU\nT2", "\n%TORYO")) { continuation =>
            val record =
              s"PI\n+\n$move\n'first\n'second\nT5\n'after$continuation"
            parser(record.replace("\n", newline)) must beValid.like { case p =>
              p.parsedSteps.value.headOption must beSome.like { case step =>
                step.metas.comments must_== List("first", "second", "after")
                step.metas.timeSpent must beSome(Duration.ofMillis(5000L))
              }
            }
          }
        }
      }
    }
    "keep an untimed move's comments separate from the next move's clock" in {
      parser("PI\n+\n+7776FU\n'first\n-3334FU\nT2\n'second") must beValid.like {
        case ParsedNotation(ParsedSteps(List(first, second)), _, _, _, _) =>
          first.metas.comments must_== List("first")
          first.metas.timeSpent must beNone
          second.metas.comments must_== List("second")
          second.metas.timeSpent must beSome(Duration.ofMillis(2000L))
      }
    }
    "multiple comments" in {
      parser("""PI,+8483FU
      'such a neat comment
      ' one more, keep com,ma
      '
      ' drop P*5e""") must beValid.like {
        case ParsedNotation(ParsedSteps(List(step)), _, _, _, _) =>
          step.metas.comments must_== List(
            "such a neat comment",
            "one more, keep com,ma",
            "drop P*5e",
          )
      }
    }
    "termination comments" in {
      parser("""PI
      +8483FU
      'such a neat comment
      ' one more
      %TORYO,T3
      'comment on termination?""") must beValid.like {
        case ParsedNotation(ParsedSteps(List(step)), _, _, _, _) =>
          step.metas.comments must_== List(
            "such a neat comment",
            "one more",
            "comment on termination?",
          )
      }
    }
    "comments in header" in {
      parser("""'HEADER COMMENT
      'HEADER2
      $SITE:lishogi
      PI33FU
      ' H3
      +8483FU
      'Something comments
      +8483FU
      %CHUDAN""") must beValid.like {
        case ParsedNotation(_, initialSfen, _, InitialPosition(init), Tags(tags)) =>
          init must_== List("HEADER COMMENT", "HEADER2", "H3")
          initialSfen must beSome
          tags.size must_== 2
      }
    }
  }

  "from initial board" in {
    parser("""V2.2
N+鈴木大介 九段
N-深浦康市 九段
$EVENT:王座戦
$SITE:東京・将棋会館
$START:2017-03-22T01:00:00.000Z
$OPENING:中飛車
P1-KY-KE-GI-KI-OU-KI-GI-KE-KY
P2 * -HI *  *  *  *  * -KA * 
P3-FU-FU-FU-FU-FU-FU-FU-FU-FU
P4 *  *  *  *  *  *  *  *  * 
P5 *  *  *  *  *  *  *  *  * 
P6 *  *  *  *  *  *  *  *  * 
P7+FU+FU+FU+FU+FU+FU+FU+FU+FU
P8 * +KA *  *  *  *  * +HI * 
P9+KY+KE+GI+KI+OU+KI+GI+KE+KY
+
+7776FU
-8384FU
    """) must beValid.like { case ParsedNotation(_, initialSfen, _, _, Tags(tags)) =>
      tags.size must_== 6
      initialSfen must beNone
      tags must contain { (tag: Tag) =>
        tag.name == Tag.Sente && tag.value == "鈴木大介 九段"
      }
      tags must contain { (tag: Tag) =>
        tag.name == Tag.Gote && tag.value == "深浦康市 九段"
      }
      tags must contain { (tag: Tag) =>
        tag.name == Tag.Site && tag.value == "東京・将棋会館"
      }
    }
  }

  "csa fixture 1" in {
    parser(csa1) must beValid.like { case ParsedNotation(ParsedSteps(ps), _, _, _, Tags(tags)) =>
      ps.size must_== 111
      tags.size must_== 8
    }
  }

  "csa fixture 2" in {
    parser(csa2) must beValid.like { case ParsedNotation(ParsedSteps(ps), _, _, _, Tags(tags)) =>
      ps.size must_== 258
      tags.size must_== 4
    }
  }

}
