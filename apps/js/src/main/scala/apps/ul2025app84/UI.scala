package apps
package ul2025app84

import cs214.webapp.*
import cs214.webapp.client.*
import cs214.webapp.client.graphics.WebClientAppInstance
import org.scalajs.dom
import scalatags.JsDom.all.*

import scala.scalajs.js.annotation.JSExportTopLevel

@JSExportTopLevel("ul2025app84_html")
object ShogiUI extends WSClientApp:
  def appId: String = "ul2025app84"
  def uiId: String  = "html"

  def init(userId: UserId, sendMessage: ujson.Value => Unit, target: dom.Element): ClientAppInstance =
    ShogiUiInstance(userId, sendMessage, target)

class ShogiUiInstance(userId: UserId, sendMessage: ujson.Value => Unit, target: dom.Element)
    extends WebClientAppInstance[Event, View](userId, sendMessage, target):

  override val wire = Wire

  private var topsidePlayer: Option[Boolean] = None

  override protected def render(userId: UserId, view: View): Frag =
    view match
      case v @ View.ChoosingSpecial(_, _, _) =>
        div(
          cls := "getlion-shogi",
          renderHeader(v)
        )

      case v @ View.Finished(_) =>
        div(
          cls := "getlion-shogi",
          renderHeader(v)
        )

      case v =>
        div(
          cls := "getlion-shogi",
          renderHeader(v),
          div(
            cls := "game-layout",
            div(
              cls := "hands-panel",
              renderHandAlly(v),
              renderHandOpponent(v)
            ),
            div(
              cls := "board-area",
              renderBoard(v)
            )
          )
        )

  // --------- Helpers images ---------

  private def renderCard(cardOpt: Option[Card], userId: UserId): Option[String] =
    cardOpt match
      case Some(card) =>
        card.cardType match
          case CardType.Lion =>
            Some(if card.owner == userId then "/static/img/lion.png" else "/static/img/lionUdown.png")
          case CardType.Elephant =>
            Some(if card.owner == userId then "/static/img/elephant.png" else "/static/img/elephantUDown.png")
          case CardType.Giraffe =>
            Some(if card.owner == userId then "/static/img/giraffe.png" else "/static/img/giraffeUDown.png")
          case CardType.Chick =>
            Some(if card.owner == userId then "/static/img/chick.png" else "/static/img/chickUDown.png")
          case CardType.Chicken =>
            Some(if card.owner == userId then "/static/img/chicken.png" else "/static/img/chickenUdown.png")
      case None => None

  // Toujours face visible (pour la main adverse)
  private def imageForType(cardType: CardType): String =
    cardType match
      case CardType.Lion     => "/static/img/lion.png"
      case CardType.Elephant => "/static/img/elephant.png"
      case CardType.Giraffe  => "/static/img/giraffe.png"
      case CardType.Chick    => "/static/img/chick.png"
      case CardType.Chicken  => "/static/img/chicken.png"

  private def formatTime(ms: Long): String =
    val totalSeconds = (ms / 1000L).toInt
    val minutes      = totalSeconds / 60
    val seconds      = totalSeconds % 60
    f"$minutes%02d:$seconds%02d"

  // --------- Board / cells ---------

  private def renderCell(row: Int, col: Int, view: View): Frag =
    view match
      case View.Finished(_)                   => div()
      case View.ChoosingSpecial(_, _, _)      => div()
      case View.Playing(
            board,
            myHand,
            opponentHand,
            selectedPos,
            selectedHandIndex,
            validMoves,
            isMyTurn,
            turnCount,
            canUseSpecial,
            mySpecialCard,
            myTimeMs,
            opponentTimeMs,
            opponentHasUnusedSpecial,
            isMyLionInCheck,
            _
          ) =>
        val currentPosition = Position(row, col)
        val cellValue       = board.cells.get(currentPosition)

        val isHighlighted =
          if isMyTurn && (selectedPos.contains(currentPosition) || validMoves.contains(currentPosition)) then
            " highlighted"
          else
            board.findLion(userId) match
              case Some(pos) if isMyLionInCheck && pos == currentPosition =>
                " checkhighlighted"
              case _ =>
                ""

        // Peut-on choisir cette case comme source ? (pièce à nous)
        val canSelectSource =
          isMyTurn && cellValue.exists(_.owner == userId)

        // A-t-on déjà une source (ou une carte en main) sélectionnée ?
        val hasSomethingSelected =
          selectedPos.isDefined || selectedHandIndex.isDefined

        // Peut-on choisir cette case comme destination ?
        val canSelectDestination =
          isMyTurn && hasSomethingSelected && validMoves.contains(currentPosition)

        // On clique seulement si ça a un effet pour ce joueur
        val onClickAttr =
          if canSelectSource || canSelectDestination then
            onclick := { (_: dom.MouseEvent) =>
              // La logique décide si c'est un coup normal ou l'utilisation de la spéciale
              sendEvent(Event.ClickCell(currentPosition))
            }
          else
            frag()

        div(
          cls := "cell" + isHighlighted,
          onClickAttr,
          renderCard(cellValue, userId).map(path =>
            img(cls := "piece", src := path, alt := "piece")
          )
        )

  private def renderBoard(view: View): Frag =
    view match
      case v @ View.Playing(
            board,
            myHand,
            opponentHand,
            selectedPos,
            selectedHandIndex,
            validMoves,
            isMyTurn,
            turnCount,
            canUseSpecial,
            mySpecialCard,
            myTimeMs,
            opponentTimeMs,
            opponentHasUnusedSpecial,
            isMyLionInCheck,
            _
          ) =>
        div(
          cls := "board",
          (0 until 4).flatMap { row =>
            (0 until 3).map { col =>
              val flip = shouldBeFlipped(v)
              if flip then renderCell(3 - row, 2 - col, v)
              else renderCell(row, col, v)
            }
          }
        )
      case _ => div()

  private def shouldBeFlipped(view: View): Boolean =
    view match
      case View.Playing(board, _, _, _, _, _, _, _, _, _, _, _, _, _,_) =>
        topsidePlayer match
          case None =>
            val amITopside = board.findLion(userId).exists(_.row < 2)
            topsidePlayer = Some(amITopside)
            amITopside
          case Some(s) => s
      case _ => false

  // --------- Hands ---------

  private def renderHandAlly(view: View): Frag =
    view match
      case View.Playing(
            _,
            myHand,
            _,
            _,
            selectedHandIndex,
            _,
            isMyTurn,
            _,
            _,
            _,
            _,
            _,
            _,
            _,
            _
          ) =>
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
                )
              }
            )
        )
      case _ =>
        div(cls := "hand ally-hand")

  private def renderHandOpponent(view: View): Frag =
    view match
      case View.Playing(
            _,
            _,
            opponentHand,
            _,
            _,
            _,
            _,
            _,
            _,
            _,
            _,
            _,
            opponentHasUnusedSpecial,
            _,
            _
          ) =>
        div(
          cls := "hand opponent-hand",
          h3("Opponent's hand"),
          if !opponentHasUnusedSpecial && opponentHand.isEmpty then
            p(cls := "empty-hand", "No pieces in hand")
          else
            div(
              cls := "hand-cards",
              // 1) Pièce cachée si l'adversaire a encore sa spéciale
              (if opponentHasUnusedSpecial then
                 Seq(
                   div(
                     cls := "hand-card opp",
                     img(
                       cls := "piece",
                       src := "/static/img/special_card_hidden.png",
                       alt := "hidden piece"
                     ),
                     span(cls := "piece-name", "hidden piece")
                   )
                 )
               else
                 Seq.empty[Frag]
              ) ++
                // 2) Pièces visibles de la main adverse
                opponentHand.map { card =>
                  val path = imageForType(card.cardType)
                  div(
                    cls := "hand-card opp",
                    img(cls := "piece", src := path, alt := "piece"),
                    span(cls := "piece-name", card.cardType.toString)
                  )
                }
            )
        )

      case _ =>
        div(cls := "hand opponent-hand")

  // --------- CSS ---------

  override def css: String = super.css +
    """
      |.getlion-shogi .board-area {
      |    position: relative;
      |    background-image: url("/static/img/background.png");
      |    background-size: contain;
      |    background-repeat: no-repeat;
      |    background-position: top center;
      |    background-color: #ffffff;
      |    display: flex;
      |    justify-content: center;
      |    align-items: flex-start;
      |    padding: 1.5rem 1rem 2rem;
      |    max-width: 32rem;
      |}
      |
      |.board {
      |    display: grid;
      |    grid-template-columns: repeat(3, 6rem);
      |    grid-template-rows: repeat(4, 6rem);
      |    background: transparent;
      |}
      |
      |.getlion-shogi .game-layout {
      |    display: flex;
      |    align-items: flex-start;
      |    gap: 2rem;
      |    margin-top: 1rem;
      |}
      |
      |.getlion-shogi .hands-panel {
      |    display: flex;
      |    flex-direction: column;
      |    gap: 1.5rem;
      |    min-width: 10rem;
      |    background-color: #f8f0e8;
      |    border-radius: 0.75rem;
      |    padding: 1rem 1.25rem;
      |    border: 1px solid #e0d4c5;
      |    box-shadow: 0 2px 4px rgba(0,0,0,0.06);
      |    flex-shrink: 0;
      |}
      |
      |.cell {
      |    display: flex;
      |    align-items: center;
      |    justify-content: center;
      |    border: 2px dashed #999;
      |    box-sizing: border-box;
      |}
      |
      |.cell.checkhighlighted {
      |    border-color: #ff0033;
      |    border-width: 3px;
      |}
      |
      |.cell.highlighted {
      |    border-color: #00ff00;
      |    border-width: 3px;
      |}
      |
      |.piece {
      |    max-width: 80%;
      |    max-height: 80%;
      |    object-fit: contain;
      |    pointer-events: none;
      |}
      |
      |.hand-cards {
      |    display: flex;
      |    flex-wrap: wrap;
      |    gap: 0.5rem 1rem;
      |    align-items: flex-start;
      |    max-width: 100%;
      |}
      |
      |.hand-card {
      |    display: flex;
      |    flex-direction: column;
      |    align-items: center;
      |}
      |
      |.hand-card + .hand-card {
      |    margin-left: 1rem;
      |}
      |
      |.hand .piece {
      |    width: 3rem;
      |    height: 3rem;
      |    max-width: none;
      |    max-height: none;
      |    pointer-events: auto;
      |    cursor: pointer;
      |}
      |
      |.piece-name {
      |    margin-top: 0.2rem;
      |}
      |
      |.special-cards {
      |    display: flex;
      |    justify-content: center;
      |    gap: 2rem;
      |    margin-top: 1.5rem;
      |}
      |
      |.special-card-button {
      |    border: none;
      |    background: transparent;
      |    padding: 0;
      |    cursor: pointer;
      |}
      |
      |.special-card-piece {
      |    width: 5rem;
      |    height: 5rem;
      |    max-width: none;
      |    max-height: none;
      |}
      |
      |.getlion-shogi .game-area {
      |    background-image: url("/static/img/background.png");
      |    background-size: contain;
      |    background-repeat: no-repeat;
      |    background-position: center;
      |    display: flex;
      |    flex-direction: column;
      |    align-items: center;
      |    gap: 1rem;
      |    padding: 1rem;
      |    border-radius: 1rem;
      |}
      |
      |.getlion-shogi h2 {
      |    text-align: center;
      |    margin-top: 0.5rem;
      |    margin-bottom: 0.75rem;
      |}
      |
      |.getlion-shogi .header {
      |    text-align: center;
      |}
      |
      |.getlion-shogi .board,
      |.getlion-shogi .hand {
      |    background: transparent;
      |}
      |
      |.new-game-button {
      |    margin-top: 1rem;
      |    padding: 0.5rem 1rem;
      |    border-radius: 0.5rem;
      |    border: 1px solid #cc6600;
      |    background-color: #ffcc80;
      |    font-weight: bold;
      |    cursor: pointer;
      |}
      |
      |.new-game-button:hover {
      |    background-color: #ffb74d;
      |}
      |
      |.clock-container {
      |    margin-top: 0.75rem;
      |    display: flex;
      |    justify-content: center;
      |    gap: 1rem;
      |}
      |
      |/* “Pills” de clock */
      |.clock-card {
      |    display: flex;
      |    align-items: center;
      |    padding: 0.4rem 0.9rem;
      |    border-radius: 9999px;
      |    background: #fdfdfd;
      |    border: 1px solid #d9e2ff;
      |    box-shadow: 0 1px 3px rgba(15, 23, 42, 0.08);
      |    column-gap: 0.55rem;
      |    font-size: 0.9rem;
      |    transition: all 0.15s ease-out;
      |}
      |
      |.clock-card.my {
      |    border-color: #22c55e33; /* vert léger */
      |}
      |
      |.clock-card.opp {
      |    border-color: #f9731633; /* orange léger */
      |}
      |
      |/* état du joueur qui pense */
      |.clock-card.active {
      |    background: #eef2ff;
      |    border-color: #4f46e5;
      |    box-shadow:
      |        0 0 0 1px rgba(79, 70, 229, 0.35),
      |        0 4px 10px rgba(15, 23, 42, 0.18);
      |    transform: translateY(-1px);
      |}
      |
      |/* petit point de couleur */
      |.clock-dot {
      |    width: 0.6rem;
      |    height: 0.6rem;
      |    border-radius: 9999px;
      |}
      |
      |.clock-dot.my-dot {
      |    background: #22c55e;
      |}
      |
      |.clock-dot.opp-dot {
      |    background: #f97316;
      |}
      |
      |/* texte de la clock */
      |.clock-text {
      |    display: flex;
      |    flex-direction: column;
      |    align-items: flex-start;
      |}
      |
      |.clock-label {
      |    font-weight: 600;
      |    font-size: 0.78rem;
      |    text-transform: uppercase;
      |    letter-spacing: 0.06em;
      |    color: #64748b;
      |}
      |
      |.clock-time {
      |    font-family: "Menlo", "Roboto Mono", ui-monospace, SFMono-Regular, monospace;
      |    font-size: 1rem;
      |}
      |""".stripMargin

  // --------- Header ---------

  private def renderHeader(view: View): Frag =
    view match
      case View.ChoosingSpecial(availableCards, iChose, opponentChose) =>
        div(
          cls := "header",
          h2("DOUBUTSU SHOGI"),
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

      case View.Playing(
            _,
            _,
            _,
            _,
            _,
            _,
            isMyTurn,
            turnCount,
            canUseSpecial,
            mySpecialCard,
            myTimeMs,
            opponentTimeMs,
            _,
            _,
            playerIds
          ) =>
            val opponentId = playerIds.filter(id => id != userId).head
              div(
          cls := "header",
          h2("DOUBUTSU SHOGI"),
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
              frag(),
          div(
            cls := "clock-container",
            div(
              cls := "clock-card my" + (if isMyTurn then " active" else ""),
              span(cls := "clock-dot my-dot"),
              div(
                cls := "clock-text",
                span(cls := "clock-label", s"$userId" ),
                span(cls := "clock-time", formatTime(myTimeMs))
              )
            ),
            div(
              cls := "clock-card opp" + (if !isMyTurn then " active" else ""),
              span(cls := "clock-dot opp-dot"),
              div(
                cls := "clock-text",
                span(cls := "clock-label", s"$opponentId"),
                span(cls := "clock-time", formatTime(opponentTimeMs))
              )
            )
          )
        )

      case View.Finished(winnerOpt) =>
        div(
          cls := "header",
          h2("DOUBUTSU SHOGI"),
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
