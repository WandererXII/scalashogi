package shogi
package format
package kif

class KifParserTest extends ShogiTest {

  import java.time.Duration

  import shogi.format.kif.KifFixtures._

  val parser = KifParser.full _

  "standard full piece names preserve the variant with and without a diagram" in {
    import shogi.variant.Standard
    val diagram = Kif.renderPosition(Position(Standard))
    forall(List("", diagram)) { setup =>
      forall(List("歩兵", "香車", "金将", "銀将", "角行", "飛車", "龍馬", "龍王")) { role =>
        parser(s"手合割：平手\n$setup\n1 ７六$role(77)") must beValid.like { case p =>
          p.variant must_== Standard
          p.initialSfen must beNone
        }
      }
    }
  }

  "explicit Chu Shogi aliases identify an empty game" in {
    forall(List("中将棋", "chushogi", "chuushogi", "CHUSHOGI")) { alias =>
      parser(s"手合割：$alias") must beValid.like { case p =>
        p.variant must_== shogi.variant.Chushogi
        p.initialSfen must beNone
      }
    }
  }
  def parseStep(str: String, lastDest: Option[Square] = None) =
    KifParser.MoveDropParser(str, lastDest, None, shogi.variant.Standard)
  def parseChushogiMove(
      str: String,
      lastDest: Option[Square] = None,
      firstLionOrig: Option[Square] = None,
  ) =
    KifParser.MoveDropParser(str, lastDest, firstLionOrig, shogi.variant.Chushogi)

  "mate awards the win to the player who made the last move" in {
    forall(
      List(
        ("1 ７六歩(77)\n2 詰み", "sente"),
        ("1 ７六歩(77)\n2 ３四歩(33)\n3 詰み", "gote"),
        ("手合割：二枚落ち\n1 ３四歩(33)\n2 詰み", "gote"),
      ),
    ) { case (record, winner) =>
      parser(record) must beValid.like { case p =>
        p.tags(_.Result) must beSome(winner)
      }
    }
  }

  "termination before any moves preserves the outcome and comments" in {
    forall(
      List(
        ("1 投了 (0:03/0:00:03)", Some("gote"), "投了"),
        ("投了", Some("gote"), "投了"),
        ("1 中断", None, "中断"),
        ("1 千日手", Some("draw"), "千日手"),
      ),
    ) { case (termination, result, value) =>
      parser(s"手合割：平手\n* initial\n$termination\n* final") must beValid.like { case p =>
        p.parsedSteps.value must beEmpty
        p.tags(_.Termination) must beSome(value)
        p.tags(_.Result) must_== result
        p.initialPosition.comments must_== List("initial")
      }
    }
  }

  "termination line detection recognizes tokens without matching header text" in {
    forall(List("1 投了", "投了", "２手目 詰み", "1 中断(0:00/)", "投了* comment", "Time-up")) { line =>
      KifParser.terminationLineRegex.matches(line) must beTrue
    }
    forall(List("先手: 投了", "* 投了", "投了について", "投了: a title", "1 ７六歩(77)")) { line =>
      KifParser.terminationLineRegex.matches(line) must beFalse
    }
  }

  "zero-move termination accepts inline comments" in {
    parser("手合割：平手\n1 投了* final") must beValid.like { case p =>
      p.tags(_.Termination) must beSome("投了")
      p.tags(_.Result) must beSome("gote")
    }
  }

  "zero-move handicap resignation awards the win to sente" in {
    parser("手合割：二枚落ち\n1 投了") must beValid.like { case p =>
      p.parsedSteps.value must beEmpty
      p.tags(_.Result) must beSome("sente")
    }
  }

  "forfeit results use sente in even games and uwate in handicap games" in {
    forall(
      List(
        ("1 不戦勝", "不戦勝", "sente"),
        ("1 不戦敗", "不戦敗", "gote"),
        ("1 ７六歩(77)\n2 不戦勝", "不戦勝", "sente"),
        ("手合割：二枚落ち\n1 不戦勝", "不戦勝", "gote"),
        ("手合割：二枚落ち\n1 ３四歩(33)\n2 不戦敗", "不戦敗", "sente"),
        ("上手：Player\n1 不戦勝", "不戦勝", "gote"),
        ("手合割：平手\n下手向けメモ：注記\n1 不戦勝", "不戦勝", "sente"),
      ),
    ) { case (record, termination, winner) =>
      parser(record) must beValid.like { case p =>
        p.tags(_.Termination) must beSome(termination)
        p.tags(_.Result) must beSome(winner)
      }
    }
  }

  "forfeit results follow board labels, not the side to move" in {
    def record(uwate: String, shitate: String) = s"""
${uwate}の持駒：なし
  ９ ８ ７ ６ ５ ４ ３ ２ １
+---------------------------+
|v香v桂v銀v金v玉v金v銀v桂v香|一
| ・v飛 ・ ・ ・ ・ ・v角 ・|二
|v歩v歩v歩v歩v歩v歩 ・v歩v歩|三
| ・ ・ ・ ・ ・ ・v歩 ・ ・|四
| ・ ・ ・ ・ ・ ・ ・ ・ ・|五
| ・ ・ ・ ・ ・ ・ ・ ・ ・|六
| 歩 歩 歩 歩 歩 歩 歩 歩 歩|七
| ・ 角 ・ ・ ・ ・ ・ 飛 ・|八
| 香 桂 銀 金 玉 金 銀 桂 香|九
+---------------------------+
${shitate}の持駒：なし
${uwate}番
1 不戦勝"""
    forall(List(("上手", "下手", "gote"), ("後手", "先手", "sente"))) { case (uwate, shitate, winner) =>
      parser(record(uwate, shitate)) must beValid.like { case p =>
        p.tags(_.Result) must beSome(winner)
      }
    }
  }

  "no-mate termination preserves the moves without assigning a result" in {
    parser("1 ７六歩(77)\n2 不詰") must beValid.like { case p =>
      p.parsedSteps.value must haveSize(1)
      p.tags(_.Termination) must beSome("不詰")
      p.tags(_.Result) must beNone
    }
  }

  "unnumbered steps with a space before the piece" in {
    parser("手合割：平手\n７六 歩(77)\n３四歩(33)") must beValid.like { case p =>
      p.parsedSteps.value must haveSize(2)
    }
    parser("手合割：平手\n1 ７六 歩(77)\n2手目 ３四 歩(33)") must beValid.like { case p =>
      p.parsedSteps.value must haveSize(2)
    }
  }

  "step numbers followed by a parenthesis" in {
    parser("手合割：平手\n1) ７六歩(77)\n2 ３四歩(33)") must beValid.like { case p =>
      p.parsedSteps.value must haveSize(2)
    }
    parser("手合割：平手\n1) 投了") must beValid.like { case p =>
      p.tags(_.Termination) must beSome("投了")
      p.tags(_.Result) must beSome("gote")
    }
    parser("1) ７六歩(77)\n2） ３四歩(33)\n変化：2手\n2) ８四歩(83)") must beValid.like {
      case ParsedNotation(ParsedSteps(List(_, second)), _, _, _, _) =>
        second.metas.variations must haveSize(1)
    }
  }

  "drop" in {
    parseStep("６四歩打") must beValid.like { case d: Drop =>
      d.role must_== Pawn
      d.square must_== Square.SQ6D
    }
  }

  "move" in {
    parseStep("７七金(78)") must beValid.like { case m: KifMove =>
      m.dest must_== Square.SQ7G
      m.orig must_== Square.SQ7H
      m.roles.head must_== Gold
      m.promotion must beFalse
    }
  }

  "chushogi move" in {
    parseChushogiMove("2八龍馬 (←4十)") must beValid.like { case m: KifMove =>
      m.dest must_== Square.SQ2H
      m.orig must_== Square.SQ4J
      m.roles.head must_== Horse
      m.roles.tail must_== List(HorsePromoted)
      m.promotion must beFalse
    }
  }

  "chushogi second lion move" in {
    parseChushogiMove("2八龍馬 (←4十)", None, Some(Square.SQ5E)) must beValid.like { case m: KifMove =>
      m.orig must_== Square.SQ5E
      m.midStep must_== Some(Square.SQ4J)
      m.dest must_== Square.SQ2H
      m.roles.head must_== Horse
      m.roles.tail must_== List(HorsePromoted)
      m.promotion must beFalse
    }
  }

  "basic" should {
    "move" in {
      parser("☗７七金(78)") must beValid.like { case p =>
        p.parsedSteps.value.headOption must beSome.like { case m: KifMove =>
          m.dest must_== Square.SQ7G
          m.orig must_== Square.SQ7H
          m.roles.head must_== Gold
          m.promotion must beFalse
        }
      }
    }
    "drop" in {
      parser("７四歩打") must beValid.like { case p =>
        p.parsedSteps.value.headOption must beSome.like { case d: Drop =>
          d.role must_== Pawn
          d.square must_== Square.SQ7D
        }
      }
    }
    "drop sfen" in {
      parser("７四P打") must beValid.like { case p =>
        p.parsedSteps.value.headOption must beSome.like { case d: Drop =>
          d.role must_== Pawn
          d.square must_== Square.SQ7D
        }
      }
    }
    "move with number" in {
      parser("1 ７七G(78)") must beValid.like { case p =>
        p.parsedSteps.value.headOption must beSome.like { case m: KifMove =>
          m.dest must_== Square.SQ7G
          m.orig must_== Square.SQ7H
          m.roles.head must_== Gold
          m.promotion must beFalse
        }
      }
    }
    "move with number and a dot" in {
      parser("42. ７7金(78)") must beValid.like { case p =>
        p.parsedSteps.value.headOption must beSome.like { case m: KifMove =>
          m.dest must_== Square.SQ7G
          m.orig must_== Square.SQ7H
          m.roles.head must_== Gold
          m.promotion must beFalse
        }
      }
    }
    "move with unconventional square string" in {
      parser("42. ７g金(7h)") must beValid.like { case p =>
        p.parsedSteps.value.headOption must beSome.like { case m: KifMove =>
          m.dest must_== Square.SQ7G
          m.orig must_== Square.SQ7H
          m.roles.head must_== Gold
          m.promotion must beFalse
        }
      }
    }
    "moves with numbers clock info" in {
      parser("""
      1 ７六歩(77) (0:12/0:0:12)
      2 ７六飛(77) (0:12/)
      """) must beValid.like { case p =>
        p.parsedSteps.value.lastOption must beSome.like { case m: KifMove =>
          m.dest must_== Square.SQ7F
          m.orig must_== Square.SQ7G
          m.roles.head must_== Rook
          m.promotion must beFalse
          m.metas.timeSpent must beSome(Duration.ofMillis(12000L))
          m.metas.timeTotal must beNone
        }
      }
    }
  }

  "promotion" should {
    "as a true" in {
      parser("3 ２二角成(88) ") must beValid.like { case p =>
        p.parsedSteps.value.headOption must beSome.like { case m: KifMove =>
          m.promotion must beTrue
        }
      }
    }
    "as a false" in {
      parser("3 ２二角不成(88) ") must beValid.like { case p =>
        p.parsedSteps.value.headOption must beSome.like { case m: KifMove =>
          m.promotion must beFalse
        }
      }
    }
  }

  "同" should {
    "simple move with 同" in {
      parseStep("同 金(78)", Some(Square.SQ7G)) must beValid.like { case m: KifMove =>
        m.dest must_== Square.SQ7G
        m.orig must_== Square.SQ7H
        m.roles.head must_== Gold
        m.promotion must beFalse
      }
    }
    "from last move" in {
      parser("""
      1 ７六歩(77) (0:12/0:0:12)
      2 同 飛(77) (0:12/0:0:12)
      """) must beValid.like { case p =>
        p.parsedSteps.value.lastOption must beSome.like { case m: KifMove =>
          m.dest must_== Square.SQ7F
          m.orig must_== Square.SQ7G
          m.roles.head must_== Rook
          m.promotion must beFalse
        }
      }
    }
    "consecutive moves" in {
      parser("""
      1 ７六歩(77) (0:12/0:0:12)
      2 同 飛(72) (0:12/0:0:12)
      3 同 角(55) (0:12/0:0:12)
      """) must beValid.like { case p =>
        p.parsedSteps.value must haveSize(3)
        p.parsedSteps.value.lastOption must beSome.like { case m: KifMove =>
          m.dest must_== Square.SQ7F
          m.orig must_== Square.SQ5E
          m.roles.head must_== Bishop
          m.promotion must beFalse
        }
      }
    }
  }
  "tags" should {
    "one tag" in {
      parser("""後手：  Me
      1 ７六歩(77)""") must beValid.like { case p =>
        p.tags.value must contain { (tag: Tag) =>
          tag.name == Tag.Gote && tag.value == """Me"""
        }
      }
    }
    "multiple tags" in {
      parser("""
        後手：俺
        Sente: Also me
        1 ７六歩(77)
      """) must beValid.like { case p =>
        p.tags.value must contain { (tag: Tag) =>
          tag.name == Tag.Gote && tag.value == """俺"""
        }
        p.tags.value must contain { (tag: Tag) =>
          tag.name == Tag.Sente && tag.value == """Also me"""
        }
      }
    }
    "empty tag is ignored" in {
      parser("""後手：
      1 ７六歩(77)""") must beValid.like { case p =>
        p.tags.value.size must_== 0
      }
    }
    "empty tag with another nonempty tag" in {
      parser("""
        後手：
        Sente: NOPE
        1 ７六歩(77)
      """) must beValid.like { case p =>
        p.tags.value must contain { (tag: Tag) =>
          tag.name == Tag.Sente && tag.value == """NOPE"""
        }
      }
    }
  }

  "comments" should {
    "comment after step" in {
      parser("""７7金(78) *▲7八歩兵 - what a comment""") must beValid.like {
        case ParsedNotation(ParsedSteps(List(step)), _, _, _, Tags(tags)) =>
          step.metas.comments must_== List("▲7八歩兵 - what a comment")
          tags must beEmpty
      }
    }
    "multiple comments" in {
      parser("""７7金(78)
      *such a neat comment
      * one more
      *
      * drop P*5e""") must beValid.like {
        case ParsedNotation(ParsedSteps(List(step)), _, _, _, _) =>
          step.metas.comments must_== List("such a neat comment", "one more", "drop P*5e")
      }
    }
    "termination comments" in {
      parser("""1 ７7金(78)
      *such a neat comment
      * one more
      2 投了 ( 0:03/ )
      * comment on termination?""") must beValid.like {
        case ParsedNotation(ParsedSteps(List(step)), _, _, _, _) =>
          step.metas.comments must_== List(
            "such a neat comment",
            "one more",
            "comment on termination?",
          )
      }
    }
    "truncate long comments after termination" in {
      val longComment = "x" * 5000
      parser(s"1 ７六歩(77)\n* before termination\n2 投了\n* $longComment") must beValid.like {
        case ParsedNotation(ParsedSteps(List(step)), _, _, _, _) =>
          step.metas.comments must_== List("before termination", "x" * 2000)
      }
    }
    "comments in header" in {
      parser("""*HEADER COMMENT
      後手：俺
      *HEADER2
      手合割：平手
      手数----指手---------消費時間--
      * H3
      1 ７六歩(77)
      * Something comments
      2 ３四歩(33)
      3 投了""") must beValid.like { case ParsedNotation(_, _, _, InitialPosition(init), _) =>
        init must_== List("HEADER COMMENT", "HEADER2", "H3")
      }
    }
    "multiple comments" in {
      parser("""７7金(78)
      * comment with hash # <- works
      *
      * or amp &, or something""") must beValid.like {
        case ParsedNotation(ParsedSteps(List(step)), _, _, _, _) =>
          step.metas.comments must_== List("comment with hash # <- works", "or amp &, or something")
      }
    }
  }

  "inline comments containing #" should {
    "be kept whole on step lines" in {
      forall(List("*", "＊")) { mark =>
        parser(s"1 ７六歩(77) ${mark}best #1 move\n変化：1手\n1 ２六歩(27) ${mark}try #2") must beValid
          .like { case p =>
            val step = p.parsedSteps.value.head
            step.metas.comments must_== List("best #1 move")
            step.metas.variations.head.value.head.metas.comments must_== List("try #2")
          }
      }
    }
    "be kept whole on termination lines" in {
      parser("1 ７六歩(77)\n2 投了 *lost #1 seed") must beValid.like { case p =>
        p.parsedSteps.value.head.metas.comments must_== List("lost #1 seed")
      }
    }
    "still be stripped when # comes first" in {
      parser("先手：A*B # note\n1 ７六歩(77) # note *not a comment") must beValid.like { case p =>
        p.tags(_.Sente) must beSome("A*B")
        p.parsedSteps.value.head.metas.comments must beEmpty
      }
    }
  }

  "times" should {
    "reject clocks outside the millisecond range in main lines and variations" in {
      forall(
        List(
          "0:01/2562047788016:00:00",
          "153722867280913:00/0:00:01",
          "0:01/2562047788015:13:00",
          "9223372036854775808:00/0:00:01",
          s"0:${"9" * 400}/0:00:01",
        ),
      ) { clock =>
        parser(s"1 ７六歩(77) ($clock)") must beInvalid
        parser(s"1 ７六歩(77)\n変化：1手\n1 ２六歩(27) ($clock)") must beInvalid
      }
    }
    "accept clocks beyond the old centisecond limit" in {
      parser("1 ７六歩(77) (357913:56.474/5965:13:56.474)") must beValid.like { case p =>
        p.parsedSteps.value.head.metas.timeSpent must beSome(Duration.ofMillis(21474836474L))
        p.parsedSteps.value.head.metas.timeTotal must beSome(Duration.ofMillis(21474836474L))
      }
    }
    "round submillisecond fractions once with HALF_UP precision" in {
      forall(
        List(
          "0.0004"                                      -> 0L,
          "0.0005"                                      -> 1L,
          "0.0014"                                      -> 1L,
          "0.0015"                                      -> 2L,
          "0.0045"                                      -> 5L,
          "0.00049999999999999999999999999999999999999" -> 0L,
        ),
      ) { case (seconds, millis) =>
        parser(s"1 ７六歩(77) (0:$seconds/0:0:01)") must beValid.like { case p =>
          p.parsedSteps.value.head.metas.timeSpent.map(_.toMillis) must beSome(millis)
        }
      }
    }
    "accept Long millisecond boundaries and reject rounded overflow" in {
      parser("1 ７六歩(77) (0:9223372036854775.807/0:0:01)") must beValid.like { case p =>
        p.parsedSteps.value.head.metas.timeSpent.map(_.toMillis) must beSome(Long.MaxValue)
      }
      parser("1 ７六歩(77) (0:9223372036854775.8075/0:0:01)") must beInvalid
    }
    "step time with hours" in {
      val expected = Duration.ofSeconds(3605L)
      forall(
        List(
          ("1:00:05/01:00:05", expected, Some(expected)),
          (" 1:00:05 / 01:00:05 ", expected, Some(expected)),
          ("01:00:05/", expected, None),
          ("1:00:05", expected, None),
          ("1:00:05.5/1:00:05.5", expected.plusMillis(500L), Some(expected.plusMillis(500L))),
          ("60:05/01:00:05", expected, Some(expected)),
        ),
      ) { case (clock, spent, total) =>
        parser(
          s"1 ７六歩(77) ($clock)\n2 投了 ($clock)\n変化：1手\n1 ２六歩(27) ($clock)",
        ) must beValid.like { case p =>
          val step = p.parsedSteps.value.head
          forall(List(step, step.metas.variations.head.value.head)) { s =>
            s.metas.timeSpent must beSome(spent)
            s.metas.timeTotal must_== total
          }
          p.parsedSteps.value must haveSize(1)
        }
      }
    }
    "both times" in {
      parser("""29 ４八玉(59) (2:25/0:8:23)""") must beValid.like {
        case ParsedNotation(ParsedSteps(List(step)), _, _, _, _) =>
          step.metas.timeSpent must_== Some(Duration.ofMillis(145000L))
          step.metas.timeTotal must_== Some(Duration.ofMillis(503000L))
      }
    }
    "both times with spaces" in {
      parser("""29 ４八玉(59) ( 2:25 / 0:8:23 )""") must beValid.like {
        case ParsedNotation(ParsedSteps(List(step)), _, _, _, _) =>
          step.metas.timeSpent must_== Some(Duration.ofMillis(145000L))
          step.metas.timeTotal must_== Some(Duration.ofMillis(503000L))
      }
    }
    "fractional time" in {
      parser("""29 ４八玉(59) (2:25.006/0:8:23.006)""") must beValid.like {
        case ParsedNotation(ParsedSteps(List(step)), _, _, _, _) =>
          step.metas.timeSpent must_== Some(Duration.ofMillis(145006L))
          step.metas.timeTotal must_== Some(Duration.ofMillis(503006L))
      }
    }
    "only step time" in {
      parser("""29 ４八玉(59) ( 2:25/)""") must beValid.like {
        case ParsedNotation(ParsedSteps(List(step)), _, _, _, _) =>
          step.metas.timeSpent must_== Some(Duration.ofMillis(145000L))
          step.metas.timeTotal must_== None
      }
    }
    "no time" in {
      parser("""29 ４八玉(59)""") must beValid.like {
        case ParsedNotation(ParsedSteps(List(step)), _, _, _, _) =>
          step.metas.timeSpent must_== None
          step.metas.timeTotal must_== None
      }
    }
    "ignore + at the end?" in {
      parser("""29 ４八玉(59) (2:25/0:8:23)+""") must beValid.like {
        case ParsedNotation(ParsedSteps(List(step)), _, _, _, _) =>
          step.metas.timeSpent must_== Some(Duration.ofMillis(145000L))
          step.metas.timeTotal must_== Some(Duration.ofMillis(503000L))
      }
    }
    "ignore zero times" in {
      parser("""29 ４八玉(59) (0:00/0:0:00)""") must beValid.like {
        case ParsedNotation(ParsedSteps(List(step)), _, _, _, _) =>
          step.metas.timeSpent must_== None
          step.metas.timeTotal must_== None
      }
    }
  }

  "properly ignore comments, bookmarks and まで..." in {
    parser("""
      後手：
      # Ignore comments
      ## double comments
      # comments in # comments
      & and bookmarks # This is not necessary
      &
      #
##&
      先手：先手 # Mid-line
      1 ７六歩(77) (00:00/00:00:00)
      まで122手で中断
    """) must beValid.like { case p =>
      p.tags.value.size must_== 1
      p.tags.value must contain { (tag: Tag) =>
        tag.name == Tag.Sente && tag.value == "先手"
      }
    }
  }

  "keep # and & inside header values" in {
    parser("""
      先手：A&B
      後手：C#D # comment
      1 ７六歩(77) (00:00/00:00:00)
    """) must beValid.like { case p =>
      p.tags(_.Sente) must beSome("A&B")
      p.tags(_.Gote) must beSome("C#D")
    }
  }

  "parse long runs of spaces in linear time" in {
    val spaces = " " * 100000
    forall(
      List(
        (s"棋戦：a${spaces}b\n1 ７六歩(77)", Some(s"a${spaces}b")),
        (s"1 ７六歩(77)${spaces}*b", None),
      ),
    ) { case (record, event) =>
      val start  = System.nanoTime()
      val result = parser(record)
      // quadratic parsing takes far longer than this
      Duration.ofNanos(System.nanoTime() - start).toMillis must be_<(5000L)
      result must beValid.like { case p =>
        p.parsedSteps.value must haveSize(1)
        p.tags(_.Event) must_== event
      }
    }
  }

  "strip # and & comments attached to step lines" in {
    parser("""
      1 ７六歩(77)#note
      2 ３四歩(33) &bookmark
      3 ２六歩(27)&x *comment & kept
      4 投了#end
    """) must beValid.like { case p =>
      p.parsedSteps.value.map(_.squares.last) must_== List(Square.SQ7F, Square.SQ3D, Square.SQ2F)
      p.parsedSteps.value(2).metas.comments must_== List("comment & kept")
      p.tags(_.Termination) must beSome("投了")
    }
  }

  "skip unknown lines in variations up to the next header" in {
    parser("""
      1 ７六歩(77)
      2 ３四歩(33)
      3 ２六歩(27)
      変化：2手
      2 ８四歩(83)
      棋譜終了
      3 ２六歩(27)
      変化：3手
      3 ６六歩(67)
    """) must beValid.like { case p =>
      val steps = p.parsedSteps.value
      steps.map(_.squares.last) must_== List(Square.SQ7F, Square.SQ3D, Square.SQ2F)
      steps(1).metas.variations.map(_.value.map(_.squares.last)) must_== List(List(Square.SQ8D))
      steps(2).metas.variations.map(_.value.map(_.squares.last)) must_== List(List(Square.SQ6F))
    }
  }

  "from position board" in {
    parser("""
      後手：
      後手の持駒：金四　銀二　香三　歩十三
        ９ ８ ７ ６ ５ ４ ３ ２ １
      +---------------------------+
      | ・ ・ ・v桂 ・ ・ ・ ・ ・|一
      |v玉 角v歩 馬 ・ ・ ・ ・ ・|二
      | ・ ・ ・ ・ ・ ・ ・ ・ ・|三
      | 桂 ・ ・v歩 ・ ・ ・ ・ ・|四
      |vとv桂 ・ ・v歩 ・ ・ ・ ・|五
      | ・ ・ 飛 ・v全 ・ ・ ・ ・|六
      |v歩 桂 ・ ・ ・ ・ ・ ・ ・|七
      | ・ 香 ・ ・ ・ ・ ・ ・ ・|八
      | ・v銀 ・ ・ 龍 ・ ・ ・ ・|九
      +---------------------------+
      先手：先手
      先手の持駒：なし
    """) must beValid.like { case p =>
      p.tags.value.size must_== 1
      p.initialSfen must beSome.like { sfen =>
        sfen.value must_== "3n5/kBp+B5/9/N2p5/+pn2p4/2R1+s4/pN7/1L7/1s2+R4 b 4g2s3l13p 1"
      }
      p.tags.value must contain { (tag: Tag) =>
        tag.name == Tag.Sente && tag.value == "先手"
      }
    }
  }

  "from handicap" in {
    parser("""
      手合割：歩三兵
      先手：
      後手：
      手数----指手---------消費時間--
      1 ７六歩(77) (00:00/00:00:00)
    """) must beValid.like { case p =>
      p.initialSfen must beSome.like { sfen =>
        sfen.value must_== "4k4/9/9/9/9/9/PPPPPPPPP/1B5R1/LNSGKGSNL w 3p 1"
      }
    }
  }

  "from standard position" in {
    parser("""
      手合割：平手
      先手：
      後手：
      手数----指手---------消費時間--
      1 ７六歩(77) (00:00/00:00:00)
    """) must beValid.like { case p =>
      p.initialSfen must beNone
    }
  }

  "variations" should {
    // Level i branches off step i and leads to level i + 1 from its own step i + 1
    def nested(levels: Int, nextSteps: Int = 1) =
      "1 ７六歩(77)\n" + (1 to levels).map { i =>
        s"変化：${i}手\n$i ７六歩(77)\n" + s"${i + 1} ７六歩(77)\n" * nextSteps
      }.mkString
    def nesting(steps: ParsedSteps): Int =
      steps.value.flatMap(_.metas.variations).map(nesting(_) + 1).maxOption | 0
    val tooDeep = "Cannot parse KIF: variation nesting exceeds 100 levels"

    "accept variations nested 100 levels deep" in {
      parser(nested(100)) must beValid.like { case p =>
        nesting(p.parsedSteps) must_== 100
      }
    }

    // ParsedNotation's toString recurses per level; around 200 levels overflows it
    "print the deepest accepted nesting on a 1 MB stack" in {
      val notation = parser(nested(100)).toOption.get
      var error    = Option.empty[Throwable]
      val thread   = new Thread(
        null,
        () =>
          try {
            notation.toString
            notation.hashCode
            ()
          } catch { case e: Throwable => error = Some(e) },
        "kif-print",
        1L << 20,
      )
      thread.start()
      thread.join()
      error must beNone
    }

    "reject variations nested more than 100 levels deep" in {
      forall(List(101, 30000)) { levels =>
        parser(nested(levels)) must beInvalid(tooDeep)
      }
    }

    "drop empty and unparsable branches beyond the nesting limit" in {
      forall(List("", "101 ５五玉打\n")) { branch =>
        parser(s"${nested(100)}変化：101手\n$branch") must beValid.like { case p =>
          nesting(p.parsedSteps) must_== 100
        }
      }
    }

    "ignore too deep branches of a dropped variation" in {
      parser(s"${nested(100)}102 ５五玉打\n変化：101手\n101 ７六歩(77)\n") must beValid.like { case p =>
        nesting(p.parsedSteps) must_== 99
      }
    }

    "parse each variation once despite repeated step numbers" in {
      parser(nested(60, nextSteps = 2)) must beValid.like { case p =>
        nesting(p.parsedSteps) must_== 60
        p.parsedSteps.value.head.metas.variations.head.value.map(_.metas.variations.size) must_==
          List(0, 1, 0)
      }
    }

    "resolve same-square branches before a two-step lion move" in {
      forall(List("仝", "同")) { same =>
        parser(s"""
          1手目 ▲7八歩兵 （←7九）
          2手目一歩目 △6四獅子 （←6三）
          2手目二歩目 △6五獅子 （←6四）
          3手目 ▲仝獅子 （←7十）
          変化：2手
          2手目 △${same}獅子 （←6三）
        """) must beValid.like { case p =>
          p.parsedSteps.value must haveSize(3)
          val lion = p.parsedSteps.value(1)
          lion.squares must_== List(Square.SQ6C, Square.SQ6D, Square.SQ6E)
          lion.metas.variations must haveSize(1)
          lion.metas.variations.head.value.head.squares.lastOption must beSome(Square.SQ7H)
          p.parsedSteps.value(2).squares.lastOption must beSome(Square.SQ6E)
        }
      }
    }

    "count a two-step lion move once without move numbers" in {
      parser("""
        ▲7八歩兵 （←7九）
        一歩目 △6四獅子 （←6三）
        二歩目 △6五獅子 （←6四）
        ▲8八歩兵 （←8九）
        △6六獅子 （←6五）
        変化：3手
        ▲9八歩兵 （←9九）
        変化：2手
        △6四獅子 （←6三）
      """) must beValid.like { case p =>
        p.variant must_== shogi.variant.Chushogi
        p.parsedSteps.value.map(_.metas.variations.size) must_== List(0, 1, 1, 0)
        p.parsedSteps.value(2).metas.variations.head.value.head.squares must_==
          List(Square.SQ9I, Square.SQ9H)
      }
    }

    "keep a variation after a two-step lion variation on the main line" in {
      forall(
        List(
          "2手目 7五獅子 （←7三）",
          "2手目一歩目 7四獅子 （←7三）\n2手目二歩目 7五獅子 （←7四）",
        ),
      ) { lionMove =>
        parser(s"""
1手目 7八歩兵 （←7九）
2手目 7三歩兵 （←7二）
3手目 6八歩兵 （←6九）
4手目 6三歩兵 （←6二）
変化：2手
$lionMove
変化：3手
3手目 5八歩兵 （←5九）
        """) must beValid.like { case p =>
          p.parsedSteps.value.map(_.metas.variations.size) must_== List(0, 1, 1, 0)
          p.parsedSteps.value(2).metas.variations.head.value.map(_.squares.last) must_==
            List(Square.SQ5H)
        }
      }
    }

    "keep the comments and clock of the first lion step" in {
      def lionMove(firstClock: String, secondClock: String) =
        s"""1手目一歩目 7八獅子 （←7九）$firstClock
*first
1手目二歩目 7七獅子 （←7八）$secondClock
*second"""
      forall(
        List(
          ("", "", None, None),
          (" (0:05/0:00:05)", "", Some(5L), Some(5L)),
          ("", " (0:07/0:00:07)", Some(7L), Some(7L)),
          (" (0:05/0:00:05)", " (0:07/0:00:12)", Some(7L), Some(12L)),
        ),
      ) { case (firstClock, secondClock, spent, total) =>
        val move = lionMove(firstClock, secondClock)
        parser(s"$move\n変化：1手\n$move") must beValid.like { case p =>
          val step = p.parsedSteps.value.head
          forall(List(step, step.metas.variations.head.value.head)) { s =>
            s.squares must_== List(Square.SQ7I, Square.SQ7H, Square.SQ7G)
            s.metas.comments must_== List("first", "second")
            s.metas.timeSpent must_== spent.map(Duration.ofSeconds(_))
            s.metas.timeTotal must_== total.map(Duration.ofSeconds(_))
          }
          p.parsedSteps.value must haveSize(1)
        }
      }
    }

    "preserve branch clocks" in {
      forall(List("1:05/0:1:05", "1:05.006/0:1:05.006")) { clock =>
        val expected =
          if (clock.contains(".")) Duration.ofMillis(65006L) else Duration.ofMillis(65000L)
        parser(s"1 ７六歩(77)\n変化：1手\n1 ２六歩(27) ($clock)") must beValid.like { case p =>
          val branch = p.parsedSteps.value.head.metas.variations.head.value.head
          branch.metas.timeSpent must beSome(expected)
          branch.metas.timeTotal must beSome(expected)
        }
      }
    }
    "first step variation" in {
      parser("""
        後手：俺
        Sente: Also me

        手数----指手---------消費時間--
          1 ７六歩(77)        ( 0:00/00:00:00)
        変化：1手
          1 ２六歩(27)        ( 0:00/00:00:00)
      """) must beValid.like { case ParsedNotation(ParsedSteps(List(step)), _, _, _, _) =>
        step.metas.variations.headOption must beSome.like { case variation =>
          variation.value must haveSize(1)
        }
      }
    }
    "keep a nested variation off the main line after a variation termination" in {
      parser("""
        1 ７六歩(77)
        2 ３四歩(33)
        3 投了

        変化：1手
        1 ２六歩(27)
        2 ８四歩(83)
        3 中断 ( 0:01/00:00:01)
        * End of the first variation

        変化：2手
        2 ４二玉(51)
      """) must beValid.like {
        case ParsedNotation(ParsedSteps(List(first, second)), _, _, _, tags) =>
          first.metas.variations must haveSize(1)
          first.metas.variations.head.value(1).metas.variations must haveSize(1)
          tags(_.Termination) must beSome("投了")
          second.metas.variations must beEmpty
      }
    }

    "attach nested variations to the right step without move numbers" in {
      parser("""
        ７六歩(77)
        ３四歩(33)

        変化：1手
        ２六歩(27)
        ８四歩(83)

        変化：2手
        ４二玉(51)
      """) must beValid.like { case ParsedNotation(ParsedSteps(List(first, _)), _, _, _, _) =>
        first.metas.variations must haveSize(1)
        val branch = first.metas.variations.head.value
        branch must haveSize(2)
        branch(0).metas.variations must beEmpty
        branch(1).metas.variations must haveSize(1)
      }
    }

    "keep nested variations nested past the end of their root variation" in {
      parser("""
        1 ７六歩(77)
        2 ３四歩(33)
        3 ２六歩(27)
        4 ８四歩(83)
        5 ２五歩(26)
        6 ８五歩(84)

        変化：1手
        1 ２六歩(27)
        2 ８四歩(83)
        3 ７六歩(77)
        4 ３四歩(33)

        変化：3手
        3 ２五歩(26)
        4 ８五歩(84)
        5 ２四歩(25)
        6 同 歩(23)

        変化：5手
        5 ７六歩(77)

        変化：2手
        2 ３四歩(33)
      """) must beValid.like { case p =>
        p.parsedSteps.value.map(_.metas.variations.size) must_== List(1, 0, 0, 0, 0, 0)
        val root = p.parsedSteps.value.head.metas.variations.head.value
        root.map(_.metas.variations.size) must_== List(0, 1, 1, 0)
        root(1).metas.variations.head.value.map(_.squares.last) must_== List(Square.SQ3D)
        val deep = root(2).metas.variations.head.value
        deep.map(_.metas.variations.size) must_== List(0, 0, 1, 0)
        deep(2).metas.variations.head.value.map(_.squares.last) must_== List(Square.SQ7F)
      }
    }

    "count unnumbered steps from the steps played header" in {
      parser("""
        手数＝41
        ７六歩(77)
        ３四歩(33)

        変化：43手
        ８四歩(83)
      """) must beValid.like { case p =>
        p.initialSfen.flatMap(_.stepNumber) must beSome(42)
        p.parsedSteps.value.map(_.metas.variations.size) must_== List(0, 1)
      }
    }

    "nested variations" in {
      parser("""
    手合割：平手
    先手：
    後手：
    手数----指手---------消費時間--
      1 ７六歩(77)        ( 0:00/00:00:00)
      2 ３四歩(33)        ( 0:00/00:00:00)
      3 ２二角成(88)       ( 0:00/00:00:00)
      4 同　銀(31)        ( 0:00/00:00:00)
      5 ２六歩(27)        ( 0:00/00:00:00)
      6 １四歩(13)        ( 0:00/00:00:00)
      7 １六歩(17)        ( 0:00/00:00:00)

    変化：6手
      6 ５四歩(53)        ( 0:00/00:00:00)
      7 ９六歩(97)        ( 0:00/00:00:00)

    変化：5手
      5 １六歩(17)        ( 0:00/00:00:00)

    変化：2手
      2 ８四歩(83)        ( 0:00/00:00:00)
      3 ８六歩(87)        ( 0:00/00:00:00)
      4 ４二玉(51)        ( 0:00/00:00:00)
      5 ４八玉(59)        ( 0:00/00:00:00)
      6 ４四歩(43)        ( 0:00/00:00:00)

    変化：6手
      6 １四歩(13)        ( 0:00/00:00:00)

    変化：4手
      4 ３四歩(33)        ( 0:00/00:00:00)

    変化：1手
      1 ２六歩(27)        ( 0:00/00:00:00)

    変化：1手
      1 ３六歩(37)        ( 0:00/00:00:00)
      """) must beValid.like { case ParsedNotation(ParsedSteps(parsedSteps), _, _, _, _) =>
        parsedSteps(5).metas.variations.headOption must beSome.like { case v =>
          v.value must haveSize(2)
        }
        parsedSteps(4).metas.variations.headOption must beSome.like { case v =>
          v.value must haveSize(1)
        }
        parsedSteps(1).metas.variations.headOption must beSome.like { case v =>
          v.value must haveSize(5)
          v.value(4).metas.variations.headOption must beSome.like { case vv =>
            vv.value must haveSize(1)
          }
          v.value(2).metas.variations.headOption must beSome.like { case vv =>
            vv.value must haveSize(1)
          }
        }
        parsedSteps(0).metas.variations must haveSize(2)
        parsedSteps(0).metas.variations.headOption must beSome.like { case v =>
          v.value must haveSize(1)
        }
        parsedSteps(0).metas.variations.lastOption must beSome.like { case v =>
          v.value must haveSize(1)
        }
      }
    }
  }

  "ending" should {
    "preserve drawn results" in {
      forall(List("持将棋", "千日手", "引き分け", "引分け")) { termination =>
        parser(s"1 ７六歩(77)\n2 $termination") must beValid.like { case p =>
          p.tags(_.Result) must beSome("draw")
          p.tags.resultColor must_== Some(None)
        }
      }
    }
    "count a sente two-step move as one turn before gote resigns" in {
      parser("""
        1手目一歩目 ▲6九獅子 （←7十）
        1手目二歩目 ▲6八獅子 （←6九）
        2 投了
      """) must beValid.like { case p =>
        p.variant.chushogi must beTrue
        p.parsedSteps.value must haveSize(1)
        // This notation-only fixture crosses occupied squares in the default setup.
        val setup = forsyth.Sfen("k11/12/12/12/12/12/12/12/12/5N6/12/11K b - 1")
        Replay.fromParsedNotation(p.copy(initialSfen = Some(setup)), identity).valid must beValid
          .like { case position =>
            position.usis.map(_.usi) must_== Vector("7j6i6h")
            position.plies must_== 1
            position.stepNumber must_== 2
          }
        p.tags(_.Result) must beSome("sente")
      }
    }
    "count a gote two-step move as one turn before sente resigns" in {
      parser("""
        1手目 ▲7八歩兵 （←7九）
        2手目一歩目 △6四獅子 （←6三）
        2手目二歩目 △6五獅子 （←6四）
        3 投了
      """) must beValid.like { case p =>
        p.variant.chushogi must beTrue
        p.parsedSteps.value must haveSize(2)
        p.tags(_.Result) must beSome("gote")
      }
    }
    "find end" in {
      parser("""
        # ---- Kifu for Windows95 V3.53 棋譜ファイル ----
        開始日時：1999/07/15(木) 19:07:12
        終了日時：1999/07/15(木) 19:07:17
        手合割：平手
        先手：先手の対局者名
        後手：後手の対局者名
        手数----指手---------消費時間-- # この行は、なくてもいい
        1 ７六歩(77) ( 0:16/ 00:00:00)
        2 ３四歩(33) ( 0:00/)
        3 投了 ( 0:03/ )
        4 中断 ( 0:03/ )
      """.trim) must beValid.like { case ParsedNotation(ParsedSteps(parsedSteps), _, _, _, tags) =>
        parsedSteps must haveSize(2)
        tags.value must contain { (tag: Tag) =>
          tag.name == Tag.Termination && tag.value == "投了"
        }
        tags.value must contain { (tag: Tag) =>
          tag.name == Tag.Result && tag.value == "gote"
        }
      }
    }
  }

  "accept also reverse variation order 1 depth" in {
    parser("""
手合割：平手
先手：
後手：

手数----指手----消費時間--
   1 ３六歩(37)
   2 ４二玉(51)
   3 ３五歩(36)
   4 ３二玉(42)
   5 ３四歩(35)
   6 ４二銀(31)
   7 ３三歩成(34)
   8 同　桂(21)

変化：1手
   1 ７六歩(77)
   2 ４二玉(51)
   3 １六歩(17)

変化：3手
   3 ９六歩(97)
   4 ３二玉(42)

変化：5手
   5 ７六歩(77)

変化：7手
   7 ３三歩(34)
    """) must beValid.like { case ParsedNotation(ParsedSteps(parsedSteps), _, _, _, _) =>
      parsedSteps(0).metas.variations.headOption must beSome.like { case v =>
        v.value must haveSize(3)
        v.value(2).metas.variations.headOption must beSome.like { case vv =>
          vv.value must haveSize(2)
        }
      }
      parsedSteps(2).metas.variations.headOption must beNone
      parsedSteps(4).metas.variations.headOption must beSome.like { case v =>
        v.value must haveSize(1)
      }
      parsedSteps(6).metas.variations.headOption must beSome.like { case v =>
        v.value must haveSize(1)
      }
    }
  }

  "kif fixture 1" in {
    parser(kif1) must beValid.like { case ParsedNotation(ParsedSteps(ps), _, v, _, tags) =>
      ps.size must_== 111
      tags.value.size must_== 9
      v.standard must beTrue
    }
  }

  "kif fixture 2" in {
    parser(kif2) must beValid.like { case ParsedNotation(ParsedSteps(ps), _, v, _, tags) =>
      ps.size must_== 193
      tags.value.size must_== 8
      v.standard must beTrue
    }
  }

  "kif fixture 3" in {
    parser(kif3) must beValid.like {
      case ParsedNotation(ParsedSteps(ps), initialSfen, v, _, tags) =>
        ps.size must_== 117
        tags.value.size must_== 9
        initialSfen must beSome
        v.standard must beTrue
    }
  }

  "kif fixture 4" in {
    parser(kif4) must beValid.like { case ParsedNotation(ParsedSteps(ps), _, v, _, _) =>
      ps.size must_== 223
      v.standard must beTrue
    }
  }

  "kif fixture 8" in {
    parser(kif8) must beValid.like { case ParsedNotation(ParsedSteps(ps), _, v, _, _) =>
      ps.size must_== 168
      v.standard must beTrue
    }
  }

  "kif fixture 9" in {
    parser(kif9) must beValid.like { case ParsedNotation(ParsedSteps(ps), _, v, _, _) =>
      ps.size must_== 85
      v.standard must beTrue
    }
  }

  "kif fixture 12" in {
    parser(kif12) must beValid.like { case ParsedNotation(ParsedSteps(ps), _, v, _, _) =>
      ps.size must_== 121
      v.standard must beTrue
    }
  }

  "kif fixture 16" in {
    parser(kif16) must beValid.like { case ParsedNotation(ParsedSteps(ps), _, v, _, _) =>
      ps.size must_== 37
      v.standard must beTrue
    }
  }

  "kif fixture 17" in {
    parser(kif17) must beValid
  }

  "minishogi" in {
    parser("""
      先手：先手
      手合割：五々将棋
    """) must beValid.like { case p =>
      p.initialSfen must beNone
      p.variant.minishogi must beTrue
    }
  }

  "alternative minishogi handicap" in {
    parser("""
      先手：先手
      手合割：5五将棋
    """) must beValid.like { case p =>
      p.initialSfen must beNone
      p.variant.minishogi must beTrue
    }
  }

  "minishogi from position" in {
    parser("""
      後手：
      後手の持駒：なし
  ５ ４ ３ ２ １
+---------------+
|v飛v角v銀v金v玉|一
| ・ ・ ・ ・v歩|二
| 歩 ・ ・ ・ ・|三
| ・ ・ ・ ・ ・|四
| 玉 金 銀 角 飛|五
+---------------+
先手の持駒：なし
先手：先手
後手番
    """) must beValid.like { case p =>
      p.tags.value.size must_== 1
      p.tags.value must contain { (tag: Tag) =>
        tag.name == Tag.Sente && tag.value == "先手"
      }
      p.initialSfen must beSome.like { sfen =>
        sfen.value must_== "rbsgk/4p/P4/5/KGSBR w - 1"
      }
      p.variant.minishogi must beTrue
    }
  }

  "chushogi kif fixture 1" in {
    parser(chushogiKif1) must beValid.like { case p =>
      p.parsedSteps.value.size must_== 129
      p.variant.chushogi must beTrue
    }
  }

  "annanshogi" in {
    parser("""
      先手：先手
      手合割：安南将棋
    """) must beValid.like { case p =>
      p.initialSfen must beNone
      p.variant.annanshogi must beTrue
    }
  }

  "annanshogi with board" in {
    parser("""
      後手：
      手合割：安南将棋
      後手の持駒：金四　銀二　香三　歩十三
        ９ ８ ７ ６ ５ ４ ３ ２ １
      +---------------------------+
      | ・ ・ ・v桂 ・ ・ ・ ・ ・|一
      |v玉 角v歩 馬 ・ ・ ・ ・ ・|二
      | ・ ・ ・ ・ ・ ・ ・ ・ ・|三
      | 桂 ・ ・v歩 ・ ・ ・ ・ ・|四
      |vとv桂 ・ ・v歩 ・ ・ ・ ・|五
      | ・ ・ 飛 ・v全 ・ ・ ・ ・|六
      |v歩 桂 ・ ・ ・ ・ ・ ・ ・|七
      | ・ 香 ・ ・ ・ ・ ・ ・ ・|八
      | ・v銀 ・ ・ 龍 ・ ・ ・ ・|九
      +---------------------------+
      先手：先手
      先手の持駒：なし
    """) must beValid.like { case p =>
      p.initialSfen must beSome.like { sfen =>
        sfen.value must_== "3n5/kBp+B5/9/N2p5/+pn2p4/2R1+s4/pN7/1L7/1s2+R4 b 4g2s3l13p 1"
      }
      p.variant.annanshogi must beTrue
    }
  }

  "kyotoshogi" in {
    val record = """
手合割：京都将棋
先手：
後手：
手数----指手---------消費時間--
   1   ３四金(25) * even without 成 should be good
   2   １二と成(11)
   3   １四歩成(15)
   4   同　香成(12)
   5   ４四玉(35)
   6   ２二飛打
   7   同　桂成(34)
   8   ４三歩打
    """
    forall(List(record, record.replace("成", ""))) { kif =>
      parser(kif) must beValid.like { case p =>
        p.parsedSteps.value.size must_== 8
        p.initialSfen must beNone
        p.variant.kyotoshogi must beTrue
        // The final fixture drop has no pawn in hand; replay the seven legal moves.
        Replay.fromParsedNotation(p, steps => ParsedSteps(steps.value.take(7))).valid must beValid
          .like { case position =>
            position.plies must_== 7
            position.board(Square.SQ2B) must beSome(Sente.gold)
            position.board(Square.SQ4D) must beSome(Sente.king)
          }
      }
    }
  }

  "kyotoshogi with handicap" in {
    parser("""
手合割：京都将棋
上手の持駒：なし
  ５ ４ ３ ２ １
+---------------+
| ・v金v玉v銀 ・|一
| ・ ・ ・ ・ ・|二
| ・ ・ ・ ・ ・|三
| ・ ・ ・ ・ ・|四
| と 銀 玉 金 歩|五
+---------------+
下手の持駒：なし
上手番
下手：S
上手：G
手数----指手---------消費時間--""") must beValid.like { case p =>
      p.initialSfen must beSome.like { sfen =>
        sfen.truncate.value must_== "1gks1/5/5/5/TSKGP w -"
      }
      p.variant.kyotoshogi must beTrue
      p.tags.value must contain { (tag: Tag) =>
        tag.name == Tag.Sente && tag.value == """S"""
      }
      p.tags.value must contain { (tag: Tag) =>
        tag.name == Tag.Gote && tag.value == """G"""
      }
    }
  }

  "checkshogi" in {
    parser("""
      先手：先手
      手合割：王手将棋
    """) must beValid.like { case p =>
      p.initialSfen must beNone
      p.variant.checkshogi must beTrue
    }
  }

  "dobutsu shogi" in {
    parser("""
手合割：どうぶつしょうぎ
先手：
後手：
手数----指手---------消費時間--
   1   ２二ひよこ(23) * comment comment
   2   同　ぞう(11)
   3   １三きりん(14)
   4   同　ぞう(22)
   5   同　ライオン(24)
    """) must beValid.like { case p =>
      p.parsedSteps.value.size must_== 5
      p.initialSfen must beNone
      p.variant.dobutsu must beTrue
    }
  }

}
