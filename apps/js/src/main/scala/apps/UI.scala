package apps
package ul2025app84

import cs214.webapp.*
import cs214.webapp.client.*
import cs214.webapp.client.graphics.WebClientAppInstance
import org.scalajs.dom
import scalatags.JsDom.all.*

import scala.scalajs.js.annotation.JSExportTopLevel
import scala.caps.use

@JSExportTopLevel("ul2025app84_html")

object ShogiUI extends WSClientApp:
    def appId: String = "ul2025app84"
    def uiId: String = "html"

    def init(userId: UserId, sendMessage: ujson.Value => Unit, target: dom.Element): ClientAppInstance =
        ShogiUiInstance(userId, sendMessage, target)
class ShogiUiInstance(userId: UserId, sendMessage: ujson.Value => Unit, target: dom.Element) extends WebClientAppInstance[Event, View](userId, sendMessage,target):

    override val wire = Wire
    private var topsidePlayer: Option[Boolean] = None
    override protected def render(userId: UserId, view:View): Frag = 
        div(
            cls := "getlion-shogi",
            renderHeader(view),
            div(
                cls:= "game-area",
                renderBoard(view),
                renderHandAlly(view),
                renderHandOpponent(view)
            )
        )
    private def renderCard(cardOpt:Option[Card], userId:UserId): Option[String] =
        cardOpt match
            case Some(card) =>
                card.cardType match
                    case CardType.Lion =>
                        Some(
                        if card.owner == userId then "/static/img/lion.png"
                        else "/static/img/lionUdown.png"
                        )

                    case CardType.Elephant =>
                        Some(
                        if card.owner == userId then "/static/img/elephant.png"
                        else "/static/img/elephantUdown.png"
                        )

                    case CardType.Giraffe =>
                        Some(
                        if card.owner == userId then "/static/img/giraffe.png"
                        else "/static/img/giraffeUdown.png"
                        )

                    case CardType.Chick =>
                        Some(
                        if card.owner == userId then "/static/img/chick.png"
                        else "/static/img/chickUdown.png"
                        )

                    case CardType.Chicken =>
                        Some(
                        if card.owner == userId then "/static/img/chicken.png"
                        else "/static/img/chickenUdown.png"
                        )
                    case null => None
            case None => None
    
    private def renderCell(row: Int, col: Int, view: View): Frag =
        view match
            case View.Finished(winner) => div()
            case View.ChoosingSpecial(availableCards, iChose, opponentChose) => div()
            case View.Playing(board, myHand, opponentHand, selectedPos, selectedHandIndex, validMoves, isMyTurn, turnCount, canUseSpecial, mySpecialCard) => 
                val currentPosition = Position(row,col)
                val cells = board.cells
                val cellValue = cells.get(currentPosition)
                val isHightlighted = if (selectedPos.contains(currentPosition) || validMoves.contains(currentPosition)) then " highlighted"
                                    else {
                                        board.findLion(userId) match
                                            case Some(pos) => if (isUsersLionInCheck(userId) && pos == currentPosition) then " checkhighlighted"
                                                              else ""
                                            case None => ""
                                    }
                                     
                div(
                    cls:= "cell" + isHightlighted,
                    onclick := {(_: dom.MouseEvent) =>
                        sendEvent(Event.ClickCell(Position(row,col)))},
                    renderCard(cellValue, userId).map(path => 
                        img(cls:= "piece", src:= path, alt:= "piece")
                    )
                )
    private def renderBoard(view:View): Frag =
        view match
            case View.Playing(board, myHand, opponentHand, selectedPos, selectedHandIndex, validMoves, isMyTurn, turnCount, canUseSpecial, mySpecialCard) =>
                div(
                    cls:= "board",
                    (0 until 4).flatMap(row => (0 until 3).map(col => 
                        val flip = shouldBeFlipped(view)
                        if (flip) then renderCell(3-row,2-col,view)
                        else renderCell(row,col,view)))
                )
            case _ => div()                  
    private def isUsersLionInCheck(userId:UserId): Boolean = 
        true
        //A UPDATE QUAND ON AURA LA METHODE FINALE

    private def renderHandAlly(view: View): Frag =
        view match
            case View.Playing(_, myHand, _, _, selectedHandIndex, _, isMyTurn, _, _, _) =>
                div(
                    cls := "hand ally-hand",
                    h3("Your hand"),
                    if myHand.isEmpty then
                        p(cls := "empty-hand", "No pieces in hand")
                    else
                        div(
                            cls := "hand-cards",
                            myHand.zipWithIndex.map { (card, idx) =>
                                val isSelected = selectedHandIndex.contains(idx)
                                val cssSel     = if isSelected then " selected" else ""
                                val imgOpt     = renderCard(Some(card), userId)
                                div(
                                    cls := "hand-card" + cssSel,
                                    if isMyTurn then
                                        onclick := { (_: dom.MouseEvent) =>
                                        sendEvent(Event.ClickHandCard(idx))
                                        }
                                    else
                                        frag(),
                                        imgOpt.map(path => img(cls := "piece", src := path, alt := "piece")),
                                        span(cls := "piece-name", card.cardType.toString)
                                )}
                        )
                )
            case _ =>
                div(cls := "hand ally-hand")

    private def renderHandOpponent(view: View): Frag =
        view match
            case View.Playing(_, _, opponentHand, _, _, _, _, _, _, mySpecialCard) =>
            // On veut masquer UNE seule carte spéciale dans la main adverse
                var hiddenAlready = false

                div(
                    cls := "hand opponent-hand",
                    h3("Opponent's hand"),
                    if opponentHand.isEmpty then
                        p(cls := "empty-hand", "No pieces in hand")
                    else
                        div(
                            cls := "hand-cards",
                            opponentHand.map { card =>
                            // Est-ce que cette carte doit être cachée ?
                                val shouldHide =
                                    mySpecialCard.isDefined &&
                                    !hiddenAlready &&
                                    card.cardType == mySpecialCard.get

                                if shouldHide then
                                    // On ne cachera que la première carte qui matche
                                    hiddenAlready = true

                                // Choix de l'image et du label
                                val (imgOpt, label) =
                                    if shouldHide then
                                        (Some("/static/img/special_card_hidden.png"), "hidden piece")
                                    else
                                        (renderCard(Some(card), userId), card.cardType.toString)

                                div(
                                    cls := "hand-card opp",
                                    imgOpt.map(path => img(cls := "piece", src := path, alt := "piece")),
                                    span(cls := "piece-name", label)
                                )}
                        )
                )

            case _ =>
                div(cls := "hand opponent-hand")
    
    private def shouldBeFlipped(view: View): Boolean = 
        view match
            case View.Playing(board, myHand, opponentHand, selectedPos, selectedHandIndex, validMoves, isMyTurn, turnCount, canUseSpecial, mySpecialCard) => 
                topsidePlayer match
                    case None => val amITopside = board.findLion(userId).get.row < 2
                                 topsidePlayer = Some(amITopside)
                                 amITopside
                    case Some(s) => s
            case _ => throw Exception("Unreachable case")


    override def css: String = super.css +
    """
    .board {
        display: grid;
        grid-template-columns: repeat(3, 4rem);
        grid-template-rows: repeat(4, 4rem);
    }

    .cell {
        display: flex;
        align-items: center;
        justify-content: center;

        border: 2px dashed #999;   /* bordure en pointillés */
        box-sizing: border-box;    /* la bordure est comprise dans la taille de la case */
    }
    .cell.checkhighlighted {
     border-color: #ff0033;
     border-width: 3px
    }
    .cell.highlighted {
    border-color: #00ff00;     /* couleur différente */
    border-width: 3px;         /* un peu plus épaisse */
    }
    .piece {
        max-width: 70%;
        max-height: 70%;
        object-fit: contain;
        pointer-events: none;
    }
    .getlion-shogi .game-area {
      /* image de fond commune */
      background-image: url("/static/img/background.png"); 
      background-size: cover;
      background-repeat: no-repeat;
      background-position: center;

      /* layout général des 3 zones */
      display: flex;
      flex-direction: column;     
      align-items: center;
      gap: 1rem;

      padding: 1rem;
      border-radius: 1rem;
  }


  .getlion-shogi .board,
  .getlion-shogi .hand {
      background: transparent;
  }
  """.stripMargin


    private def renderHeader(view: View): Frag =
        view match
            case View.ChoosingSpecial(availableCards, iChose, opponentChose) =>
                div(
                    cls := "header",
                    h2("KAWAYNE SHOGI"),
                    h3("Choosing special card"),
                    p(
                    if !iChose then
                        "Pick one of the following special cards:"
                    else if !opponentChose then
                        "You chose your special card. Waiting for your opponent…"
                    else
                        "Both players chose their special card. The game will start soon."
                    ),
                    // On montre les boutons seulement si ce joueur n’a pas encore choisi
                    if !iChose then
                    div(
                        cls := "special-cards",
                        for cardType <- availableCards yield
                        button(
                            cls := "special-card-button",
                            onclick := { (_: dom.MouseEvent) =>
                            sendEvent(Event.ChooseSpecialCard(cardType))
                            },
                            cardType.toString
                        )
                    )
                    else
                    frag()
                )

            case View.Playing(_, _, _, _, _, _, isMyTurn, turnCount, canUseSpecial, mySpecialCard) =>
                div(
                    cls := "header",
                    h2("KAWAYNE SHOGI"),
                    p(
                    if isMyTurn then s"It's your turn (turn $turnCount)."
                    else s"Opponent's turn (turn $turnCount)."
                    ),
                    mySpecialCard match
                    case Some(ct) =>
                        p(
                        b("Special: "),
                        s"$ct – " + (if canUseSpecial then "you can use it now." else "not available yet.")
                        )
                    case None =>
                        frag()
                )

            case View.Finished(winnerOpt) =>
                div(
                    cls := "header",
                    h2("KAWAYNE SHOGI"),
                    winnerOpt match
                    case Some(w) => p(s"Game over. Winner: $w.")
                    case None    => p("Game over. Draw.")
                )

