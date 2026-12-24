package shogi
package format
package csa

import shogi.format.csa.Csa._
import shogi.format.forsyth.Sfen
import shogi.format.usi.Usi
import shogi.variant.Standard

class CsaModelTest extends ShogiTest {

  "initial comments render as separate CSA comment lines and survive import" in {
    val comments = List("first", "second")
    val rendered = Csa(Nil, None, Initial(comments)).render

    rendered.linesIterator.filter(_.startsWith("'")).toList must_== List("'first", "'second")
    CsaParser.full(rendered) must beValid.like { case parsed =>
      parsed.initialPosition.comments must_== comments
    }
  }

  "multiline initial comments prefix every line and preserve comment normalization" in {
    val rendered = Csa(Nil, None, Initial(List("first\n\nsecond", "third, fourth"))).render

    rendered.linesIterator.filter(_.startsWith("'")).toList must_==
      List("'first", "'second", "'third, fourth")
    CsaParser.full(rendered) must beValid.like { case parsed =>
      parsed.initialPosition.comments must_== List("first", "second", "third, fourth")
    }
  }

  "empty initial comments add no comment lines and survive import" in {
    val rendered = Csa(Nil, None).render

    rendered.linesIterator.exists(_.startsWith("'")) must beFalse
    CsaParser.full(rendered) must beValid.like { case parsed =>
      parsed.initialPosition.comments must beEmpty
    }
  }

  "render the first move with the side inferred from the SFEN position" in {
    val sfen = Sfen("4k4/9/4R4/9/9/9/9/9/4K4")
    val move = Usi.WithRole(Usi("5a4a").get, King)
    val csa  = Csa(List(NotationStep(1, move)), Some(sfen))

    csa.render.linesIterator.toList.takeRight(2) must_== List("-", "-5141OU")
  }

  "checkmate export and import preserve the winner for either color" in {
    forall(
      List(
        (Sfen("4k4/9/4G4/4R4/9/9/9/9/4K4 b - 1"), "5c5b", Sente),
        (Sfen("4k4/9/9/9/9/4r4/4g4/9/4K4 w - 1"), "5g5h", Gote),
      ),
    ) { case (sfen, move, winner) =>
      val usi = Usi(move).get
      Replay.fromUsi(List(usi), Some(sfen), Standard).valid must beValid.like { case position =>
        position.status must_== Some(Status.Mate)
        position.winner must beSome(winner)
      }
      createTerminationStep(Status.Mate, winnerTurn = false, Some(winner)) must beSome.like {
        case termination =>
          termination must_== "%TSUMI"
          val csa = Csa(
            steps = List(NotationStep(1, Usi.WithRole(usi, Gold), result = Some(termination))),
            initialSfen = Some(sfen),
          )
          CsaParser.full(csa.render) must beValid.like { case parsed =>
            parsed.tags(_.Termination) must beSome("TSUMI")
            parsed.tags(_.Result) must beSome(winner.fold("sente", "gote"))
          }
      }
    }
  }

  "signed illegal-action terminations preserve the winner on import" in {
    forall(List(Status.PerpetualCheck, Status.Mate)) { status =>
      forall(List[Color](Sente, Gote)) { winner =>
        createTerminationStep(status, winnerTurn = true, Some(winner)) must beSome.like {
          case termination =>
            CsaParser.full(s"PI\n+\n+7776FU\n$termination") must beValid.like { case p =>
              p.tags(_.Result) must beSome(winner.fold("sente", "gote"))
            }
        }
      }
    }
  }

  "draw export and import preserve the result" in {
    createTerminationStep(Status.Draw, winnerTurn = false, None) must beSome.like {
      case termination =>
        termination must_== "%HIKIWAKE"
        CsaParser.full(s"PI\n+\n+7776FU\n$termination") must beValid.like { case p =>
          p.tags(_.Result) must beSome("draw")
        }
    }
  }

  "render only the positive hand counts in a CSA position" in {
    val hand     = Hand(Map[DroppableRole, Int](Pawn -> -1, Gold -> 1))
    val position = Sfen("4k4/9/9/9/9/9/9/9/4K4 b - 1").toPosition(Standard).get
    val rendered = renderPosition(position.withHands(Hands(hand, Hand.empty)))

    rendered.linesIterator.filter(_.startsWith("P+")).toList must_== List("P+00KI")
  }

  "render csa position - board, hands, turn, from random sfen" in {
    renderPosition(
      Sfen("lnG6/2+P4+Sn/kp3+S3/2p6/1n7/9/9/7K1/9 w GS2r2b2gsn3l15p").toPosition(Standard).get,
    ) must_== """P1-KY-KE+KI *  *  *  *  *  * 
P2 *  * +TO *  *  *  * +NG-KE
P3-OU-FU *  *  * +NG *  *  * 
P4 *  * -FU *  *  *  *  *  * 
P5 * -KE *  *  *  *  *  *  * 
P6 *  *  *  *  *  *  *  *  * 
P7 *  *  *  *  *  *  *  *  * 
P8 *  *  *  *  *  *  * +OU * 
P9 *  *  *  *  *  *  *  *  * 
P+00KI00GI
P-00HI00HI00KA00KA00KI00KI00GI00KE00KY00KY00KY00FU00FU00FU00FU00FU00FU00FU00FU00FU00FU00FU00FU00FU00FU00FU
-"""
  }

}
