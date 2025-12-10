package apps.ul2025app84

import cs214.webapp.*
import cs214.webapp.utils.WebappSuite
import scala.util.{Success, Failure}

class Tests extends WebappSuite[Either[Tick, Event], State, View]:

  val sm = Logic()
  val uid1: UserId = "alice"
  val uid2: UserId = "bob"
  val clients = Seq(uid1, uid2)

  // --- HELPER: Execute transition and return the new state ---
  def next(state: State, uid: UserId, event: Event): State =
    sm.transition(state)(uid, Right(event)) match
      case Success(actions) =>
        actions.collectFirst { case Action.Render(s) => s }
          .getOrElse(fail(s"Transition succeeded but produced no Render action. Actions: $actions"))
      case Failure(e) => 
        fail(s"Transition failed with exception: ${e.getMessage}")

  // --- HELPER: Execute tick transition and return the new state ---
  def tick(state: State): State =
    sm.transition(state)(uid1, Left(Tick(System.currentTimeMillis()))) match
      case Success(actions) =>
        actions.collectFirst { case Action.Render(s) => s }
          .getOrElse(fail(s"Tick transition succeeded but produced no Render action. Actions: $actions"))
      case Failure(e) => 
        fail(s"Tick transition failed with exception: ${e.getMessage}")

  // --- HELPER: Create a dummy state ---
  def makeState(
      board: Board, 
      p1Hand: List[Card] = Nil, 
      p2Hand: List[Card] = Nil, 
      current: UserId = uid1,
      phase: GamePhase = GamePhase.Playing,
      specialCards: Map[UserId, CardType] = Map.empty,
      turnCount: Int = 0,
      specialCardUsed: Set[UserId] = Set.empty,
      player1TimeMs: Long = 10 * 60 * 1000,
      player2TimeMs: Long = 10 * 60 * 1000
  ): State =
    State(
      board = board,
      players = (uid1, uid2),
      currentPlayer = current,
      player1Hand = p1Hand,
      player2Hand = p2Hand,
      selectedPos = None,
      selectedHandIndex = None,
      turnCount = turnCount,
      specialCards = specialCards,
      specialCardUsed = specialCardUsed,
      phase = phase,
      winner = None,
      player1TimeMs = player1TimeMs,
      player2TimeMs = player2TimeMs
    )

  // --------------------------------------------------------
  // TESTS
  // --------------------------------------------------------

  test("Initialization: Game starts in ChoosingSpecial phase") {
    val state = sm.init(clients)
    assert(state.phase == GamePhase.ChoosingSpecial)
    assert(state.turnCount == 0)
    assert(state.board.cells.nonEmpty)
    assert(state.player1TimeMs == 10 * 60 * 1000)
    assert(state.player2TimeMs == 10 * 60 * 1000)
  }

  test("Phase Transition: ChoosingSpecial -> Playing") {
    var state = sm.init(clients)

    // 1. Alice chooses
    state = next(state, uid1, Event.ChooseSpecialCard(CardType.Elephant))
    assert(state.phase == GamePhase.ChoosingSpecial)
    assert(state.specialCards(uid1) == CardType.Elephant)

    // 2. Bob chooses
    state = next(state, uid2, Event.ChooseSpecialCard(CardType.Giraffe))
    assert(state.phase == GamePhase.Playing)
    
    assert(state.getHand(uid1).exists(_.cardType == CardType.Elephant))
    assert(state.getHand(uid2).exists(_.cardType == CardType.Giraffe))
  }

  test("Gameplay: Standard Movement (4x3 Board)") {
    // Setup: P1 Chick at (2, 1), Empty at (1, 1)
    // Board is 4 rows (0-3) x 3 cols (0-2)
    val board = Board(Map(Position(2, 1) -> Card(CardType.Chick, uid1)))
    var state = makeState(board)

    // 1. Select Piece
    state = next(state, uid1, Event.ClickCell(Position(2, 1)))
    assert(state.selectedPos.contains(Position(2, 1)))

    // 2. Move Piece Forward (North)
    state = next(state, uid1, Event.ClickCell(Position(1, 1)))
    
    assert(state.board(Position(2, 1)).isEmpty)
    assert(state.board(Position(1, 1)).exists(_.cardType == CardType.Chick))
    assert(state.currentPlayer == uid2)
  }

  test("Gameplay: Capture Mechanics") {
    // Setup: P1 Lion at (1, 1), P2 Chick at (1, 2)
    // (1, 2) is valid (Row 1, Col 2)
    val board = Board(Map(
      Position(1, 1) -> Card(CardType.Lion, uid1),
      Position(1, 2) -> Card(CardType.Chick, uid2)
    ))
    var state = makeState(board)

    state = next(state, uid1, Event.ClickCell(Position(1, 1))) // Select
    state = next(state, uid1, Event.ClickCell(Position(1, 2))) // Capture

    assert(state.board(Position(1, 2)).exists(_.owner == uid1))
    assert(state.getHand(uid1).exists(_.cardType == CardType.Chick))
    assert(state.currentPlayer == uid2)
  }

  test("Gameplay: Drop (Parachutage)") {
    val board = Board(Map.empty)
    var state = makeState(board, p1Hand = List(Card(CardType.Elephant, uid1)))

    state = next(state, uid1, Event.ClickHandCard(0))
    // Dropping at (2, 0)
    state = next(state, uid1, Event.ClickCell(Position(2, 0)))

    assert(state.board(Position(2, 0)).exists(_.cardType == CardType.Elephant))
    assert(state.getHand(uid1).isEmpty)
    assert(state.currentPlayer == uid2)
  }

  test("Restrictions: Suicide (Moving into Check)") {
    // Board 4x3 Setup:
    // P1 (Bottom) Lion at (3, 1)
    // P2 (Top) Giraffe at (1, 1)
    
    // P2 Giraffe at (1, 1) attacks N, S, E, W.
    // It attacks (2, 1) (South of Giraffe).
    
    // If P1 Lion moves from (3, 1) to (2, 1), it enters the Giraffe's range.
    val board = Board(Map(
      Position(3, 1) -> Card(CardType.Lion, uid1),
      Position(1, 1) -> Card(CardType.Giraffe, uid2) 
    ))
    var state = makeState(board)

    // 1. Select Lion
    state = next(state, uid1, Event.ClickCell(Position(3, 1)))

    // 2. Try to move North to (2, 1) -> Suicide!
    val stateAfterAttempt = next(state, uid1, Event.ClickCell(Position(2, 1)))

    // Assertions: Move should be rejected (State unchanged regarding piece position)
    assert(stateAfterAttempt.board(Position(3, 1)).exists(_.cardType == CardType.Lion), "Lion should not have moved")
    assert(stateAfterAttempt.currentPlayer == uid1, "Turn should not have passed")
  }

  test("Restrictions: Illegal Drop (Chick on last row)") {
    // P1 (Bottom) cannot drop Chick on Row 0
    val board = Board(Map.empty)
    var state = makeState(board, p1Hand = List(Card(CardType.Chick, uid1)))

    state = next(state, uid1, Event.ClickHandCard(0))
    val stateAfterAttempt = next(state, uid1, Event.ClickCell(Position(0, 0)))

    assert(stateAfterAttempt.board.cells.isEmpty) 
    assert(stateAfterAttempt.currentPlayer == uid1)
  }

  test("Win Condition: Capture Lion") {
    val board = Board(Map(
      Position(1, 1) -> Card(CardType.Lion, uid1),
      Position(1, 2) -> Card(CardType.Lion, uid2)
    ))
    var state = makeState(board)

    state = next(state, uid1, Event.ClickCell(Position(1, 1)))
    state = next(state, uid1, Event.ClickCell(Position(1, 2)))

    assert(state.phase == GamePhase.Finished)
    assert(state.winner.contains(uid1))
  }

  test("Special Card Usage") {
    // 1. Setup Board : On place les Lions pour que la partie continue
    val board = Board(Map(
      Position(3, 0) -> Card(CardType.Lion, uid1),
      Position(0, 0) -> Card(CardType.Lion, uid2)
    ))

    // 2. Config de l'état "prêt à jouer"
    // IMPORTANT : Pour que la logique actuelle fonctionne sans modification,
    // on doit simuler que la carte spéciale est DÉJÀ dans la main et DÉJÀ sélectionnée.
    var state = makeState(
      board = board,
      // On insère l'Eléphant physiquement dans la main pour que l'index 0 soit valide
      p1Hand = List(Card(CardType.Elephant, uid1)), 
      specialCards = Map(uid1 -> CardType.Elephant),
      turnCount = 3
    )
    
    // On force la sélection de l'index 0
    state = state.copy(selectedHandIndex = Some(0))

    // 3. Action : Placer la carte spéciale en (2, 1)
    val target = Position(2, 1)
    state = next(state, uid1, Event.PlaceSpecialCard(target))

    // 4. Assertions
    assert(state.phase == GamePhase.Playing, "Game should continue")
    assert(state.board(target).exists(_.cardType == CardType.Elephant), "Special card placed")
    assert(state.specialCardUsed.contains(uid1), "Card marked as used")
    
    // La logique (telle qu'écrite précédemment) enlève la carte de la main
    assert(state.getHand(uid1).isEmpty, "Hand should be empty now")
    assert(state.currentPlayer == uid2, "Turn passed")
  }

  // --------------------------------------------------------
  // CLOCK TESTS
  // --------------------------------------------------------

  test("Clock: Time decrements on tick during Playing phase") {
    val board = Board(Map(Position(1, 1) -> Card(CardType.Lion, uid1)))
    var state = makeState(board, player1TimeMs = 60000, player2TimeMs = 60000)

    state = tick(state)

    assert(state.player1TimeMs == 59000, "Player 1's time should decrement by 1000ms")
    assert(state.player2TimeMs == 60000, "Player 2's time should not change")
  }

  test("Clock: Time does not decrement during ChoosingSpecial phase") {
    var state = sm.init(clients)
    val initialTime = state.player1TimeMs

    state = tick(state)

    assert(state.player1TimeMs == initialTime, "Time should not decrement during ChoosingSpecial")
  }

  test("Clock: Time does not decrement during Finished phase") {
    val board = Board(Map(Position(1, 1) -> Card(CardType.Lion, uid1)))
    var state = makeState(board, phase = GamePhase.Finished, player1TimeMs = 60000)

    state = tick(state)

    assert(state.player1TimeMs == 60000, "Time should not decrement during Finished phase")
  }

  test("Clock: Player loses when time reaches zero") {
    val board = Board(Map(Position(1, 1) -> Card(CardType.Lion, uid1)))
    var state = makeState(board, player1TimeMs = 500, player2TimeMs = 60000)

    state = tick(state)

    assert(state.phase == GamePhase.Finished, "Game should end")
    assert(state.winner.contains(uid2), "Player 2 should win by timeout")
    assert(state.player1TimeMs == 0, "Player 1's time should be 0")
  }

  test("Clock: Correct player's time decrements after turn switch") {
  val board = Board(Map(
    Position(3, 1) -> Card(CardType.Lion, uid1),
    Position(2, 1) -> Card(CardType.Chick, uid1),
    Position(0, 1) -> Card(CardType.Lion, uid2),
    Position(1, 1) -> Card(CardType.Chick, uid2)
  ))
  var state = makeState(board, player1TimeMs = 60000, player2TimeMs = 60000)

  // Player 1 captures the Chick (not the Lion)
  state = next(state, uid1, Event.ClickCell(Position(2, 1)))
  state = next(state, uid1, Event.ClickCell(Position(1, 1))) // Capture Chick

  assert(state.phase == GamePhase.Playing, "Game should continue after capturing Chick")
  assert(state.currentPlayer == uid2)

  // Tick should now decrement player 2's time
  state = tick(state)

  assert(state.player1TimeMs == 60000, "Player 1's time should not change")
  assert(state.player2TimeMs == 59000, "Player 2's time should decrement")
}

  // --------------------------------------------------------
  // WIRE TESTS
  // --------------------------------------------------------

  test("Wire: Events Round-Trip") {
    // List of representative events to test
    val events = List(
      Event.NewGame,
      Event.ClickCell(Position(0, 0)),
      Event.ClickCell(Position(3, 2)),
      Event.ClickHandCard(0),
      Event.ClickHandCard(10),
      Event.ChooseSpecialCard(CardType.Lion),
      Event.ChooseSpecialCard(CardType.Chicken),
      Event.PlaceSpecialCard(Position(1, 1))
    )

    for event <- events do
      val json = Wire.eventFormat.encode(event)
      val decoded = Wire.eventFormat.decode(json)
      assert(decoded == Success(event), s"Failed to round-trip event: $event")
  }

  test("Wire: View ChoosingSpecial Round-Trip") {
    val view = View.ChoosingSpecial(
      availableCards = List(CardType.Elephant, CardType.Giraffe),
      iChose = true,
      opponentChose = false
    )

    val json = Wire.viewFormat.encode(view)
    val decoded = Wire.viewFormat.decode(json)
    assert(decoded == Success(view))
  }

  test("Wire: View Finished Round-Trip") {
    // Case 1: With a winner
    val v1 = View.Finished(Some(uid1))
    assert(Wire.viewFormat.decode(Wire.viewFormat.encode(v1)) == Success(v1))

    // Case 2: No winner (Tie or Draw)
    val v2 = View.Finished(None)
    assert(Wire.viewFormat.decode(Wire.viewFormat.encode(v2)) == Success(v2))
  }

  test("Wire: View Playing Round-Trip (Complex Case)") {
    // Create a complex state with all Options set to Some
    val board = Board(Map(
      Position(0, 0) -> Card(CardType.Lion, uid1),
      Position(1, 1) -> Card(CardType.Chick, uid2)
    ))

    val view = View.Playing(
      board = board,
      myHand = List(Card(CardType.Elephant, uid1)),
      opponentHand = List(Card(CardType.Giraffe, uid2)),
      selectedPos = Some(Position(0, 0)),
      selectedHandIndex = Some(1),
      validMoves = Set(Position(0, 1), Position(1, 0)),
      isMyTurn = true,
      turnCount = 5,
      canUseSpecial = true,
      mySpecialCard = Some(CardType.Chicken),
      myTimeMs = 300000,
      opponentTimeMs = 450000
    )

    val json = Wire.viewFormat.encode(view)
    val decoded = Wire.viewFormat.decode(json)
    
    // We check that the data survived the JSON transformation intact
    assert(decoded == Success(view), "Failed to round-trip complex Playing view")
  }

  test("Wire: View Playing Round-Trip (Empty/None Case)") {
    // Create a state with empty lists and None values
    val view = View.Playing(
      board = Board(Map.empty),
      myHand = Nil,
      opponentHand = Nil,
      selectedPos = None,
      selectedHandIndex = None,
      validMoves = Set.empty,
      isMyTurn = false,
      turnCount = 0,
      canUseSpecial = false,
      mySpecialCard = None,
      myTimeMs = 600000,
      opponentTimeMs = 600000
    )

    val json = Wire.viewFormat.encode(view)
    val decoded = Wire.viewFormat.decode(json)
    
    assert(decoded == Success(view), "Failed to round-trip empty Playing view")
  }