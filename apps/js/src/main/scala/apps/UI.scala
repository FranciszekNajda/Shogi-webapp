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

    override protected def render(userId: UserId, view: View): Frag =
        view match
            // Écran "choosing special" : pas de plateau ni de mains
            case view @ View.ChoosingSpecial(_, _, _) =>
                div(
                    cls := "getlion-shogi",
                    renderHeader(view)
            )

            // Écran "finished" : pareil, juste le message + bouton
            case view @ View.Finished(_) =>
                div(
                    cls := "getlion-shogi",
                    renderHeader(view)
            )

            // Tous les autres cas (Playing etc.) : layout complet
            case view =>
                div(
                    cls := "getlion-shogi",
                    renderHeader(view),
                    div(
                    cls := "game-layout",
                    div(
                        cls := "hands-panel",
                        renderHandAlly(view),
                        renderHandOpponent(view)
                    ),
                    div(
                        cls := "board-area",
                        renderBoard(view)
                    )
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
                        else "/static/img/elephantUDown.png"
                        )

                    case CardType.Giraffe =>
                        Some(
                        if card.owner == userId then "/static/img/giraffe.png"
                        else "/static/img/giraffeUDown.png"
                        )

                    case CardType.Chick =>
                        Some(
                        if card.owner == userId then "/static/img/chick.png"
                        else "/static/img/chickUDown.png"
                        )

                    case CardType.Chicken =>
                        Some(
                        if card.owner == userId then "/static/img/chicken.png"
                        else "/static/img/chickenUdown.png"
                        )
                    case null => None
            case None => None

    private def imageForType(cardType: CardType): String =
        cardType match
            case CardType.Lion      => "/static/img/lion.png"
            case CardType.Elephant  => "/static/img/elephant.png"
            case CardType.Giraffe   => "/static/img/giraffe.png"
            case CardType.Chick     => "/static/img/chick.png"
            case CardType.Chicken   => "/static/img/chicken.png"

    
    private def renderCell(row: Int, col: Int, view: View): Frag =
        view match
            case View.Finished(winner) => div()
            case View.ChoosingSpecial(availableCards, iChose, opponentChose) => div()
            case View.Playing(board, myHand, opponentHand, selectedPos, selectedHandIndex, validMoves, isMyTurn, turnCount, canUseSpecial, mySpecialCard, opponentHasUnusedSpecial, isMyLionInCheck) => 
                val currentPosition = Position(row,col)
                val cells = board.cells
                val cellValue = cells.get(currentPosition)
                val isHightlighted =
                    if selectedPos.contains(currentPosition) || validMoves.contains(currentPosition) then
                        " highlighted"
                        else
                    board.findLion(userId) match
                        case Some(pos) =>
                            if isUsersLionInCheck(view) && pos == currentPosition then
                            " checkhighlighted"
                            else ""
                        case None => ""


                // Peut-on choisir cette case comme source ? (pièce à nous)
                val canSelectSource =
                    isMyTurn && cellValue.exists(_.owner == userId)

                // A-t-on déjà une source (ou une carte en main) sélectionnée ?
                val hasSomethingSelected =
                    selectedPos.isDefined || selectedHandIndex.isDefined

                // Peut-on choisir cette case comme destination ?
                val canSelectDestination =
                    isMyTurn && hasSomethingSelected && validMoves.contains(currentPosition)

                // On ajoute onClick seulement si le clic a un effet
                val onClickAttr =
                    if canSelectSource || canSelectDestination then
                    onclick := { (_: dom.MouseEvent) =>
                        if (canUseSpecial && selectedHandIndex.isDefined && selectedHandIndex == Some(0) ) then 
                            sendEvent(Event.PlaceSpecialCard(currentPosition))
                        else
                            sendEvent(Event.ClickCell(currentPosition))
                    }
                    else
                        frag()

                div(
                    cls := "cell" + isHightlighted,
                    onClickAttr,
                    renderCard(cellValue, userId).map(path =>
                    img(cls := "piece", src := path, alt := "piece")
                    )
                )
                
    private def renderBoard(view:View): Frag =
        view match
            case View.Playing(board, myHand, opponentHand, selectedPos, selectedHandIndex, validMoves, isMyTurn, turnCount, canUseSpecial, mySpecialCard, opponentHasUnusedSpecial, isMyLionInCheck) =>
                div(
                    cls:= "board",
                    (0 until 4).flatMap(row => (0 until 3).map(col => 
                        val flip = shouldBeFlipped(view)
                        if (flip) then renderCell(3-row,2-col,view)
                        else renderCell(row,col,view)))
                )
            case _ => div()

    private def isUsersLionInCheck(view: View): Boolean = 
        view match
            case View.Playing(_, _, _, _, _, _, _, _, _, _, _, isMyLionInCheck) => isMyLionInCheck
            case _ => false
    

    private def renderHandAlly(view: View): Frag =
        view match
            case View.Playing(_, myHand, _, _, selectedHandIndex, _, isMyTurn, _, _, _, _, _) =>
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
            case View.Playing(_, _, opponentHand, _, _, _, _, _, _, opponentSpecialCard, _, _) =>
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
                                val shouldHide =
                                    opponentSpecialCard.isDefined &&
                                    !hiddenAlready

                                if shouldHide then hiddenAlready = true

                                val (imgOpt, label) =
                                    if shouldHide then
                                        (Some("/static/img/special_card_hidden.png"), "hidden piece")
                                    else
                                        (renderCard(Some(card), userId), card.cardType.toString)

                                div(
                                    cls := "hand-card opp",
                                    imgOpt.map(path => img(cls := "piece", src := path, alt := "piece")),
                                    span(cls := "piece-name", label)
                                )
                            }
                        )
                )
            case _ =>
                div(cls := "hand opponent-hand")
    
    private def shouldBeFlipped(view: View): Boolean = 
        view match
            case View.Playing(board, myHand, opponentHand, selectedPos, selectedHandIndex, validMoves, isMyTurn, turnCount, canUseSpecial, mySpecialCard, opponentHasUnusedSpecial, isMyLionInCheck) => 
                topsidePlayer match
                    case None => val amITopside = board.findLion(userId).get.row < 2
                                 topsidePlayer = Some(amITopside)
                                 amITopside
                    case Some(s) => s
            case _ => throw Exception("Unreachable case")


    override def css: String = super.css +
        """
        .getlion-shogi .board-area {
            position: relative;
            background-image: url("/static/img/background.png");
            background-size: contain;
            background-repeat: no-repeat;
            background-position: top center;
            background-color: #ffffff;
            display: flex;
            justify-content: center;
            align-items: flex-start;

            padding: 1.5rem 1rem 2rem;
            max-width: 32rem;
        }
        .board {
            display: grid;
            grid-template-columns: repeat(3, 6rem);
            grid-template-rows: repeat(4, 6rem);
            background: transparent;
        }
        .getlion-shogi .game-layout {
            display: flex;
            align-items: flex-start;
            gap: 2rem;           
            margin-top: 1rem;
        }
        .getlion-shogi .hands-panel {
            display: flex;
            flex-direction: column;
            gap: 1.5rem;
            min-width: 10rem;
                background-color: #f8f0e8;      /* beige clair, bien distinct du blanc */
            border-radius: 0.75rem;
            padding: 1rem 1.25rem;
            border: 1px solid #e0d4c5;
            box-shadow: 0 2px 4px rgba(0,0,0,0.06);
            flex-shrink: 0;
        }
        .cell {
            display: flex;
            align-items: center;
            justify-content: center;
            border: 2px dashed #999;
            box-sizing: border-box;
        }

        .cell.checkhighlighted {
            border-color: #ff0033;
            border-width: 3px;
        }

        .cell.highlighted {
            border-color: #00ff00;
            border-width: 3px;
        }

        .piece {
            max-width: 80%;
            max-height: 80%;
            object-fit: contain;
            pointer-events: none;
        }

        .hand-cards {
            display: flex;
            flex-wrap: wrap;
            gap: 0.5rem 1rem;
            align-items: flex-start;
            flex-wrap: wrap;
            gap: 0.5rem 1rem;
            max-width: 100%;
        }

        .hand-card {
            display: flex;
            flex-direction: column;
            align-items: center;
        }

        .hand-card + .hand-card {
            margin-left: 1rem;
        }

        .hand .piece {
            width: 3rem;
            height: 3rem;
            max-width: none;
            max-height: none;
            pointer-events: auto;
            cursor: pointer;
        }

        .piece-name {
            margin-top: 0.2rem;
        }

        .special-cards {
            display: flex;
            justify-content: center;
            gap: 2rem;
            margin-top: 1.5rem;
        }

        .special-card-button {
            border: none;
            background: transparent;
            padding: 0;
            cursor: pointer;
        }

        .special-card-piece {
            width: 5rem;
            height: 5rem;
            max-width: none;
            max-height: none;
        }

        .getlion-shogi .game-area {
            background-image: url("/static/img/background.png");
            background-size: contain;
            background-repeat: no-repeat;
            background-position: center;
            display: flex;
            flex-direction: column;
            align-items: center;
            gap: 1rem;

            padding: 1rem;
            border-radius: 1rem;
        }
        .getlion-shogi h2 {
            text-align: center;
            margin-top: 0.5rem;
            margin-bottom: 0.75rem;
        }
        .getlion-shogi .header {
            text-align: center;
        }
        .getlion-shogi .board,
        .getlion-shogi .hand {
            background: transparent;
        } .new-game-button {
            margin-top: 1rem;
            padding: 0.5rem 1rem;
            border-radius: 0.5rem;
            border: 1px solid #cc6600;
            background-color: #ffcc80;
            font-weight: bold;
            cursor: pointer;
        }
        .new-game-button:hover {
            background-color: #ffb74d;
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
                    if !iChose then
                        div(
                            cls := "special-cards",
                            for cardType <- availableCards yield
                                button(
                                    cls := "special-card-button",
                                    onclick := { (_: dom.MouseEvent) =>
                                        sendEvent(Event.ChooseSpecialCard(cardType))
                                    },
                                    renderCard(Some(Card(cardType, userId)), userId).map(path =>
                                        img(cls := "special-card-piece", src := path, alt := cardType.toString)
                                    )
                                )
                            )
                        else
                            frag()
                )

            case View.Playing(_, _, _, _, _, _, isMyTurn, turnCount, canUseSpecial, mySpecialCard, _, _) =>
                div(
                    cls := "header",
                    h2("KAWAYNE SHOGI"),
                    p(
                    if isMyTurn then s"It's your turn (turn ${turnCount + 1})."
                    else s"Opponent's turn (turn ${turnCount + 1})."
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
                    case Some(w) =>
                        p(s"Game over. Winner: $w.")
                    case None =>
                        p("Game over. Draw."),
                    button(
                    cls := "new-game-button",
                    onclick := { (_: dom.MouseEvent) =>
                        sendEvent(Event.NewGame)
                    },
                    "Play again"
                    )
                )

