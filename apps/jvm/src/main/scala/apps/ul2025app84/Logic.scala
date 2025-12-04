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
        val specialCards: Map[UserId, CardType] = Map.empty // to modify
        val specialCardUsed: Set[UserId] = Set.empty
        val phase: GamePhase = GamePhase.Playing
        val winner: Option[UserId] = None

        State(board, players, currentPlayer, player1Hand, player2Hand, selectedPos, selectedHandIndex, 
                turnCount, specialCards, specialCardUsed, phase, winner)

         


    override def transition(state: State)(userId: UserId, event: Event): Try[Seq[Action[State]]] = 
        ???

    override def project(state: State)(userId: UserId): View = 
        ???
}
