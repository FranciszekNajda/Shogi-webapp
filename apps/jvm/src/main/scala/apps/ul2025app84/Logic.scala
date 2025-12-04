package apps.ul2025app84

import cs214.webapp.* 
import cs214.webapp.server.StateMachine
import scala.util.Try

class Logic extends StateMachine[Event, State, View]{
    override val appInfo: AppInfo = AppInfo(
        id = "ul2025app84",
        name = "KAWAYNE SHOGI",
        description = "Small version of shogi where each player moves a card.",
        year = 2025
    )

    val wire = apps.ul2025app84.Wire

    val availableSpecialCards: Set[CardType] = Set(CardType.Elephant, CardType.Giraffe, CardType.Chick)

    override def init(clients: Seq[UserId]): State =
        val player1 = clients(0)
        val player2 = clients(1)

        val board: Board = Board.initial(player1, player2)
        val players: (UserId, UserId) = (player1, player2)
        val currentPlayer: UserId = player1
        val player1Hand: List[Card] = List(Card(CardType.Chick, player1), Card(CardType.Giraffe, player1), 
                                            Card(CardType.Lion, player1), Card(CardType.Elephant, player1))
        val player2Hand: List[Card] = List(Card(CardType.Elephant, player2), Card(CardType.Lion, player2), 
                                            Card(CardType.Giraffe, player2), Card(CardType.Lion, player2))
        val selectedPos: Option[Position] = None
        val selectedHandIndex: Option[Int] = None
        val turnCount: Int = 0
        val specialCards: Map[UserId, CardType] = Map.empty 
        val specialCardUsed: Set[UserId] = Set.empty
        val phase: GamePhase = GamePhase.ChoosingSpecial
        val winner: Option[UserId] = None

        State(board, players, currentPlayer, player1Hand, player2Hand, selectedPos, selectedHandIndex, 
                turnCount, specialCards, specialCardUsed, phase, winner)

    override def transition(state: State)(userId: UserId, event: Event): Try[Seq[Action[State]]] = 
        Try {
            (state.phase,event) match {
                case (GamePhase.ChoosingSpecial, Event.ChooseSpecialCard(cardType)) => {
                    require(state.phase == GamePhase.ChoosingSpecial, "Not in ChoosingSpecial phase")
                    require(availableSpecialCards.contains(cardType), "Invalid special card choice")
                    require(!state.specialCards.contains(userId), "Already chose special card")

                    val newSpecialCards = state.specialCards + (userId -> cardType)
                    val allChose = newSpecialCards.size == 2

                    val newPhase = if allChose then GamePhase.Playing else GamePhase.ChoosingSpecial

                    Seq(Action.Render(state.copy(
                        specialCards = newSpecialCards,
                        phase = newPhase
                    )))
                case (GamePhase.Playing, Event.ClickCell(pos)) => 
                    // Handle ClickCell event in Playing phase
                    ???
                case (GamePhase.Playing, Event.ClickHandCard(index)) =>
                    // Handle ClickHandCard event in Playing phase
                    ???
                case (GamePhase.Playing, Event.PlaceSpecialCard(pos)) =>
                    // Handle PlaceSpecialCard event in Playing phase
                    ???
                case (GamePhase.Finished, Event.NewGame) =>
                    // Handle NewGame event in Finished phase
                    ???
                case _ => throw new IllegalArgumentException("Invalid event for the current game phase")
            }
        }

    override def project(state: State)(userId: UserId): View = 
        ???
}
