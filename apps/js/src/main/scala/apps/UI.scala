
import cs214.webapp.*
import cs214.webapp.client.*
import cs214.webapp.client.graphics.WebClientAppInstance
import org.scalajs.dom
import scalatags.JsDom.all.*

import scala.scalajs.js.annotation.JSExportTopLevel
import apps.ul2025app84.*
import ujson.True


object ShogiUI extends WSClientApp:
    def appId: String = "ul2025app84"
    def uiId: String = "html"

    def init(userId: UserId, sendMessage: ujson.Value => Unit, target: dom.Element): ClientAppInstance =
        ShogiUiInstance(userId, sendMessage, target)
class ShogiUiInstance(userId: UserId, sendMessage: ujson.Value => Unit, target: dom.Element) extends WebClientAppInstance[Event, View](userId, sendMessage,target):

    override val wire = Wire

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
                        if card.owner == userId then "img/lion.png"
                        else "img/lionUdown.png"
                        )

                    case CardType.Elephant =>
                        Some(
                        if card.owner == userId then "img/elephant.png"
                        else "img/elephantUdown.png"
                        )

                    case CardType.Giraffe =>
                        Some(
                        if card.owner == userId then "img/giraffe.png"
                        else "img/giraffeUdown.png"
                        )

                    case CardType.Chick =>
                        Some(
                        if card.owner == userId then "img/chick.png"
                        else "img/chickUdown.png"
                        )

                    case CardType.Chicken =>
                        Some(
                        if card.owner == userId then "img/chicken.png"
                        else "img/chickenUdown.png"
                        )
                    case _ => None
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
                    (0 until 4).flatMap(row => (0 until 3).map(col => renderCell(row,col,view)))
                )
            case _ => div()                  
    private def isUsersLionInCheck(userId:UserId): Boolean = 
        true
        //A UPDATE QUAND ON AURA LA METHODE FINALE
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
    """

    private def renderHeader(view:View): Frag =
        div(
            cls:= "header"
        )
    private def renderHandAlly(view:View): Frag =
        div(
            cls:= "allyheader"
        )

    private def renderHandOpponent(view:View): Frag = 
        div(
            cls:="opponentheader"
        )
