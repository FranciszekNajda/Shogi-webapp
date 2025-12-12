package apps.ul2025app84

import cs214.webapp.*
import cs214.webapp.server.ClockDrivenStateMachine
import scala.util.Try

/**
 * Game logic for KAWAYNE SHOGI (Dobutsu Shogi variant).
 *
 * A two-player strategy game on a 4x3 board where each player tries to
 * capture the opponent's Lion or reach the opponent's back row with their own Lion.
 * Players choose a special card at game start that can be deployed from hand.
 * Each player has a 10-minute clock at the end of which they loose.
 */
class Logic extends ClockDrivenStateMachine[Event, State, View]:

    override val appInfo: AppInfo = AppInfo(
        id = "ul2025app84",
        name = "KAWAYNE SHOGI",
        description = "Small version of shogi where each player moves a card on a 4x3 board trying to capture the opponent's Lion.",
        year = 2025
    )

    override val clockDrivenWire = apps.ul2025app84.Wire

    // Tick every second
    override val clockPeriodMs: Int = 1000

    // 10 minutes in milliseconds
    val initialTimeMs: Long = 10 * 60 * 1000

    val availableSpecialCards: Set[CardType] = Set(CardType.Elephant, CardType.Giraffe, CardType.Chick)

    // Initialization 
    override def init(clients: Seq[UserId]): State =
        require(clients.length == 2,"The game is playable only with 2 players !")
        val (player1, player2) = (clients(0), clients(1))
        State(
            board = Board.initial(player1, player2),
            players = (player1, player2),
            currentPlayer = player1,
            player1Hand = List.empty,
            player2Hand = List.empty,
            selectedPos = None,
            selectedHandIndex = None,
            turnCount = 0,
            specialCards = Map.empty,
            specialCardUsed = Set.empty,
            phase = GamePhase.ChoosingSpecial,
            winner = None,
            player1TimeMs = initialTimeMs,
            player2TimeMs = initialTimeMs
        )

    // State Transitions 
    override def transition(state: State)(userId: UserId, event: Either[Tick, Event]): Try[Seq[Action[State]]] =
        Try:
            event match
                case Left(_) => handleTick(state)
                case Right(gameEvent) => handleGameEvent(state, userId, gameEvent)

    // Clock tick handler
    private def handleTick(state: State): Seq[Action[State]] =
        state.phase match
            case GamePhase.Playing =>
                val currentTime = state.getTimeMs(state.currentPlayer)
                val newTime = currentTime - clockPeriodMs

                if newTime <= 0 then
                    Seq(Action.Render(state
                        .updateTime(state.currentPlayer, 0)
                        .copy(
                            phase = GamePhase.Finished,
                            winner = Some(state.opponent(state.currentPlayer))
                        )
                    ))
                else
                    Seq(Action.Render(state.updateTime(state.currentPlayer, newTime)))

            case _ =>
                Seq(Action.Render(state))

    // Game event handler
    private def handleGameEvent(state: State, userId: UserId, event: Event): Seq[Action[State]] =
        (state.phase, event) match
            case (GamePhase.ChoosingSpecial, Event.ChooseSpecialCard(cardType)) =>
                handleChooseSpecialCard(state, userId, cardType)

            case (GamePhase.Playing, Event.ClickCell(pos)) =>
                handleClickCell(state, userId, pos)

            case (GamePhase.Playing, Event.ClickHandCard(index)) =>
                handleClickHandCard(state, userId, index)

            case (GamePhase.Finished, Event.NewGame) =>
                Seq(Action.Render(init(Seq(state.players._1, state.players._2))))

            case _ =>
                throw new IllegalArgumentException("Invalid event for the current game phase")

    // Event Handlers 

    /** Handles special card selection during the ChoosingSpecial phase. */
    private def handleChooseSpecialCard(state: State, userId: UserId, cardType: CardType): Seq[Action[State]] =
        require(availableSpecialCards.contains(cardType), "Invalid special card choice")

        if state.specialCards.contains(userId) then
            Seq(Action.Alert("You have already chosen your special card."), Action.Render(state))
        else
            val newSpecialCards = state.specialCards + (userId -> cardType)
            val newHand = Card(cardType, userId) :: state.getHand(userId)
            val allChose = newSpecialCards.size == 2

            Seq(Action.Render(state.copy(
                specialCards = newSpecialCards,
                player1Hand = if userId == state.players._1 then newHand else state.player1Hand,
                player2Hand = if userId == state.players._2 then newHand else state.player2Hand,
                phase = if allChose then GamePhase.Playing else GamePhase.ChoosingSpecial
            ).ensuring(s => 
                s.specialCards.contains(userId) && 
                s.getHand(userId).headOption.exists(_.cardType == cardType),
                "Special card selection postcondition failed"
            )))

    /** Handles cell clicks: selecting pieces, moving, or dropping from hand. */
    private def handleClickCell(state: State, userId: UserId, pos: Position): Seq[Action[State]] =
        if state.currentPlayer != userId then
            Seq(Action.Render(state))
        else
            val validMoves = computeValidMoves(state, userId)

            if state.board(pos).exists(_.owner == state.currentPlayer) then
                Seq(Action.Render(state.copy(selectedPos = Some(pos), selectedHandIndex = None)))
            else if state.selectedHandIndex.isDefined && state.selectedHandIndex.get == 0 &&
                    state.canUseSpecialCard(userId) then
                handlePlaceSpecialCard(state, userId, pos)
            else if state.selectedHandIndex.isDefined then
                handleDropFromHand(state, pos, validMoves)
            else if state.selectedPos.isDefined then
                handleMoveFromBoard(state, pos, validMoves)
            else
                Seq(Action.Render(state))

    /** Handles dropping a card from hand onto the board. */
    private def handleDropFromHand(state: State, pos: Position, validMoves: Set[Position]): Seq[Action[State]] =
        if !validMoves.contains(pos) then
            Seq(Action.Render(state))
        else
            val index = state.selectedHandIndex.get
            val card = state.getHand(state.currentPlayer)(index)
            val isP1 = state.currentPlayer == state.players._1
            val originalHandSize = state.getHand(state.currentPlayer).size
            val newState = state.copy(
                board = state.board.place(pos, card),
                currentPlayer = state.opponent(state.currentPlayer),
                player1Hand = removeFromHandAt(state.player1Hand, index, isP1),
                player2Hand = removeFromHandAt(state.player2Hand, index, !isP1),
                turnCount = incrementTurnIfPlayer2(state),
                selectedHandIndex = None,
                selectedPos = None
            )
            checkForGameEnd(newState)

    /** Handles moving a piece from one board position to another. */
    private def handleMoveFromBoard(state: State, pos: Position, validMoves: Set[Position]): Seq[Action[State]] =
        if !validMoves.contains(pos) then
            Seq(Action.Render(state))
        else
            val sourcePos = state.selectedPos.get

            if state.board.isEmpty(pos) then
                val newState = state.copy(
                    board = state.board.move(sourcePos, pos),
                    currentPlayer = state.opponent(state.currentPlayer),
                    turnCount = incrementTurnIfPlayer2(state),
                    selectedHandIndex = None,
                    selectedPos = None
                ).ensuring(s => 
                    s.board.isEmpty(sourcePos) && !s.board.isEmpty(pos),
                    "Move postcondition failed"
                )
                checkForGameEnd(newState)
            else
                handleCapture(state, sourcePos, pos)

    /** Handles capturing an opponent's piece. */
    private def handleCapture(state: State, sourcePos: Position, targetPos: Position): Seq[Action[State]] =
        val capturedCard = state.board(targetPos).get
        val capturingPlayer = state.currentPlayer
        val cardToAdd = 
            if capturedCard.canDemote then Card(CardType.Chick, capturingPlayer)
            else Card(capturedCard.cardType, capturingPlayer)

        val isP1 = capturingPlayer == state.players._1
        val originalHandSize = state.getHand(capturingPlayer).size
        val newState = state.copy(
            board = state.board.remove(targetPos).move(sourcePos, targetPos),
            currentPlayer = state.opponent(capturingPlayer),
            player1Hand = if isP1 then state.player1Hand :+ cardToAdd else state.player1Hand,
            player2Hand = if !isP1 then state.player2Hand :+ cardToAdd else state.player2Hand,
            turnCount = incrementTurnIfPlayer2(state),
            selectedHandIndex = None,
            selectedPos = None
        ).ensuring(s => 
            s.board.isEmpty(sourcePos) && 
            !s.board.isEmpty(targetPos) &&
            s.getHand(capturingPlayer).size == originalHandSize + 1,
            "Capture postcondition failed"
        )
        checkForGameEnd(newState)

    /** Handles selecting a card from the player's hand. */
    private def handleClickHandCard(state: State, userId: UserId, index: Int): Seq[Action[State]] =
        if state.currentPlayer != userId then
            Seq(Action.Render(state))
        else if index < 0 || index >= state.getHand(userId).length then
            Seq(Action.Render(state))
        else
            Seq(Action.Render(state.copy(selectedHandIndex = Some(index), selectedPos = None)))

    /** Handles placing the special card on the board. */
    private def handlePlaceSpecialCard(state: State, userId: UserId, pos: Position): Seq[Action[State]] =
        require(!state.specialCardUsed.contains(userId), "Special card already used")

        if !state.canUseSpecialCard(userId) then
            Seq(Action.Alert("You can not use your special card yet!"), Action.Render(state))
        else if !computeValidMoves(state, userId).contains(pos) then
            Seq(Action.Render(state))
        else
            val isP1 = userId == state.players._1
            val newState = state.copy(
                specialCardUsed = state.specialCardUsed + userId,
                turnCount = incrementTurnIfPlayer2(state),
                player1Hand = if isP1 then state.player1Hand.drop(1) else state.player1Hand,
                player2Hand = if !isP1 then state.player2Hand.drop(1) else state.player2Hand,
                board = state.board.place(pos, Card(state.specialCards(userId), userId)),
                selectedPos = None,
                selectedHandIndex = None,
                currentPlayer = state.opponent(userId)
            ).ensuring(s => 
                s.specialCardUsed.contains(userId) && !s.board.isEmpty(pos),
                "Special card placement postcondition failed"
            )
            checkForGameEnd(newState)

    // View Projection 
    override def project(state: State)(userId: UserId): View =
        state.phase match
            case GamePhase.ChoosingSpecial =>
                View.ChoosingSpecial(
                    availableCards = availableSpecialCards.toList,
                    iChose = state.specialCards.contains(userId),
                    opponentChose = state.specialCards.contains(state.opponent(userId))
                )

            case GamePhase.Playing =>
                val opponent = state.opponent(userId)
                val visibleOpponentHand =
                    if !state.specialCardUsed.contains(opponent) then state.getHand(opponent).drop(1)
                    else state.getHand(opponent)

                View.Playing(
                    board = state.board,
                    myHand = state.getHand(userId),
                    opponentHand = visibleOpponentHand,
                    selectedPos = state.selectedPos,
                    selectedHandIndex = state.selectedHandIndex,
                    validMoves = computeValidMoves(state, userId),
                    isMyTurn = state.currentPlayer == userId,
                    turnCount = state.turnCount,
                    canUseSpecial = state.canUseSpecialCard(userId),
                    mySpecialCard = if !state.specialCardUsed.contains(userId) then state.specialCards.get(userId) else None,
                    myTimeMs = state.getTimeMs(userId),
                    opponentTimeMs = state.getTimeMs(opponent),
                    opponentHasUnusedSpecial = !state.specialCardUsed.contains(opponent),
                    isMyLionInCheck = state.isInCheck(userId)._1,
                    playerIds = state.players.toList
                )

            case GamePhase.Finished =>
                View.Finished(state.winner)

    // Move Computation 
    /**
     * Computes all valid moves for the given player based on current selection.
     * Returns empty set if it's not the player's turn or nothing is selected.
     */
    private def computeValidMoves(state: State, userId: UserId): Set[Position] =
        require(state.phase == GamePhase.Playing, "Not in Playing phase")

        if state.currentPlayer != userId then Set.empty
        else
            (state.selectedPos, state.selectedHandIndex) match
                case (None, None) => Set.empty
                case (Some(sourcePos), None) => computeBoardMoves(state, userId, sourcePos)
                case (None, Some(index)) => computeDropMoves(state, userId, index)
                case _ => throw new IllegalArgumentException("Invalid selection state")

    /** Computes valid destinations for moving a piece already on the board. */
    private def computeBoardMoves(state: State, userId: UserId, sourcePos: Position): Set[Position] =
        if !sourcePos.isValid || state.board.isEmpty(sourcePos) then
            Set.empty
        else
            val card = state.board.cells(sourcePos)
            if card.owner != userId then
                Set.empty
            else
                state.authorizedMoves(card)
                    .flatMap(dir => sourcePos.move(dir))
                    .filter(target => state.board(target).forall(_.owner != userId)) 
                    .filter(target => !state.willBeInCheck(sourcePos, target))
                    .ensuring(_.forall(_.isValid), "All board moves must be valid positions")

    /** Computes valid drop positions for a card from hand. */
    private def computeDropMoves(state: State, userId: UserId, index: Int): Set[Position] =
        val hand = state.getHand(userId)
        if index < 0 || index >= hand.length then
            Set.empty
        else if index == 0 && !state.canUseSpecialCard(userId) && !state.specialCardUsed.contains(userId) then
            Set.empty
        else
            val cardToDrop = hand(index)
            state.board.emptyPositions.toSet
                .filter(pos => isValidDropPosition(cardToDrop.cardType, pos, userId, state))
                .filter(pos => !wouldBeInCheckAfterDrop(state, userId, pos, cardToDrop))
                .ensuring(_.forall(state.board.isEmpty), "All drop positions must be empty")

    /** Validates drop position rules (Chick cannot be dropped on promotion row). */
    private def isValidDropPosition(cardType: CardType, pos: Position, userId: UserId, state: State): Boolean =
        cardType match
            case CardType.Chick =>
                val promotionRow = if userId == state.players._1 then 0 else 3
                pos.row != promotionRow
            case _ => true

    /** Returns true if dropping a card at pos would leave the player in check. */
    private def wouldBeInCheckAfterDrop(state: State, userId: UserId, pos: Position, card: Card): Boolean =
        val nextBoard = state.board.place(pos, card)
        state.copy(board = nextBoard).isInCheck(userId)._1

    // Win/Loss Detection
    /** Returns true if the player has at least one legal move available. */
    private def hasLegalMoves(state: State, player: UserId): Boolean =
        val hasBoardMoves = state.board.playerPieces(player).exists((startPos, card) =>
            state.authorizedMoves(card).exists(dir =>
                startPos.move(dir).exists(target =>
                    state.board(target).forall(_.owner != player) &&
                    !state.willBeInCheck(startPos, target)
                )
            )
        )

        lazy val hasHandMoves = state.getHand(player).nonEmpty &&
            state.board.emptyPositions.exists(pos =>
                state.getHand(player).exists(card =>
                    !wouldBeInCheckAfterDrop(state, player, pos, card)
                )
            )

        hasBoardMoves || hasHandMoves

    /**
     * Determines if a player has lost the game.
     * 
     * Loss conditions:
     *  - Lion was captured
     *  - Opponent's Lion reached their goal row (and is not in check)
     *  - No legal moves available (stalemate)
     */
    private def didLose(state: State, userId: UserId): Boolean =
        require(state.phase == GamePhase.Playing, "Not in playing phase")

        val myLionCaptured = state.board.findLion(userId).isEmpty

        val opponent = state.opponent(userId)
        val opponentLionReachedGoal = state.board.findLion(opponent).exists { pos =>
            val goalRow = if opponent == state.players._1 then 0 else 3
            pos.row == goalRow && !state.isInCheck(opponent)._1
        }

        myLionCaptured || opponentLionReachedGoal || !hasLegalMoves(state, userId)

    /** Checks if current player lost and transitions to Finished phase if so. */
    private def checkForGameEnd(state: State): Seq[Action[State]] =
        if didLose(state, state.currentPlayer) then
            Seq(Action.Render(state.copy(
                phase = GamePhase.Finished,
                winner = Some(state.opponent(state.currentPlayer))
            )))
        else
            Seq(Action.Render(state))

    // Hand Management Helpers
    /** Removes card at index from hand if isP1 is true, otherwise returns unchanged. */
    private def removeFromHandAt(hand: List[Card], index: Int, isP1: Boolean): List[Card] =
        if isP1 then 
            hand.patch(index, Nil, 1)
                .ensuring(_.size == hand.size - 1, "Hand size must decrease by 1")
        else hand

    /** Increments turn count only after player 2's turn (full round completed). */
    private def incrementTurnIfPlayer2(state: State): Int =
        if state.currentPlayer == state.players._2 then state.turnCount + 1 else state.turnCount