    package apps.ul2025app84

    import cs214.webapp.* 
    import cs214.webapp.server.StateMachine
    import scala.util.Try

    class Logic extends StateMachine[Event, State, View]:
        override val appInfo: AppInfo = AppInfo(
            id = "ul2025app84",
            name = "KAWAYNE SHOGI",
            description = "Small version of shogi where each player moves a card on a 4x3 board trying to capture the opponent's Lion.",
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
            val player1Hand: List[Card] = List.empty
            val player2Hand: List[Card] = List.empty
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
            Try: 
                (state.phase,event) match 

                    case (GamePhase.ChoosingSpecial, Event.ChooseSpecialCard(cardType)) => 
                        require(availableSpecialCards.contains(cardType), "Invalid special card choice")

                        if(state.specialCards.contains(userId)) then
                            Seq(Action.Alert("You have already chosen your special card."), Action.Render(state))
                        else
                            val newSpecialCards = state.specialCards + (userId -> cardType) 
                            val newPlayerHand = Card(cardType, userId) :: state.getHand(userId)

                            val allChose = newSpecialCards.size == 2

                            val newPhase = if allChose then GamePhase.Playing else GamePhase.ChoosingSpecial

                            Seq(Action.Render(state.copy(
                                specialCards = newSpecialCards,
                                player1Hand = if userId == state.players._1 then newPlayerHand else state.player1Hand,
                                player2Hand = if userId == state.players._2 then newPlayerHand else state.player2Hand,
                                phase = newPhase
                            )))

                    case (GamePhase.Playing, Event.ClickCell(pos)) => 
                        val validMoves = computeValidMoves(state, userId)
                        if (state.selectedHandIndex.isDefined) then
                            if !validMoves.contains(pos) then
                                Seq(Action.Render(state))
                            else 
                                val index = state.selectedHandIndex.get
                                val card = state.getHand(state.currentPlayer)(index)
                                val player1Hand = 
                                    if state.currentPlayer == state.players._1 then 
                                        (for (i <- 0 until state.player1Hand.size if i != index) yield state.player1Hand(i)).toList
                                    else 
                                        state.player1Hand
                                val player2Hand = 
                                    if state.currentPlayer == state.players._2 then 
                                        (for (i <- 0 until state.player2Hand.size if i != index) yield state.player2Hand(i)).toList
                                    else 
                                        state.player2Hand

                                val tempState = state.copy(
                                        board = state.board.place(pos, card),
                                        currentPlayer = state.opponent(state.currentPlayer),
                                        player1Hand = player1Hand,
                                        player2Hand = player2Hand,
                                        turnCount = if state.currentPlayer == state.players._2 then state.turnCount + 1 else state.turnCount,
                                        selectedHandIndex = None,
                                        selectedPos = None
                                )
                                if didLose(tempState, tempState.currentPlayer) then
                                    Seq(Action.Render(tempState.copy(
                                        phase = GamePhase.Finished,
                                        winner = Some(tempState.opponent(tempState.currentPlayer))
                                    )))
                                else
                                    Seq(Action.Render(tempState))

                        else if (state.selectedPos.isDefined) then
                            if !validMoves.contains(pos) then
                                Seq(Action.Render(state)) 
                            else
                                val sourcePos = state.selectedPos.get
                                val card = state.board(sourcePos).get
                                if state.board.isEmpty(pos) then
                                    val tempState = state.copy(
                                        board = state.board.move(sourcePos, pos),
                                        currentPlayer = state.opponent(state.currentPlayer),
                                        turnCount = if state.currentPlayer == state.players._2 then state.turnCount + 1 else state.turnCount,
                                        selectedHandIndex = None,
                                        selectedPos = None,
                                        phase = GamePhase.Playing,
                                        winner = None
                                    )
                                    if didLose(tempState, tempState.currentPlayer) then
                                        Seq(Action.Render(tempState.copy(
                                            phase = GamePhase.Finished,
                                            winner = Some(tempState.opponent(tempState.currentPlayer))
                                        )))
                                    else
                                        Seq(Action.Render(tempState))
                                else
                                    val oppCard =  state.board(pos).get
                                    val player1Hand = 
                                        if state.currentPlayer == state.players._1 then 
                                            state.player1Hand :+ {
                                                oppCard.cardType match
                                                    case CardType.Chicken => Card(CardType.Chick, state.currentPlayer)
                                                    case _ => Card(oppCard.cardType, state.currentPlayer)
                                            }
                                        else 
                                            state.player1Hand
                                    val player2Hand = 
                                        if state.currentPlayer == state.players._2 then 
                                            state.player2Hand :+ {
                                                oppCard.cardType match
                                                    case CardType.Chicken => Card(CardType.Chick, state.currentPlayer)
                                                    case _ => Card(oppCard.cardType, state.currentPlayer)
                                            }
                                        else 
                                            state.player2Hand

                                    val tempState = state.copy(
                                        board = state.board.remove(pos).move(sourcePos, pos),
                                        currentPlayer = state.opponent(state.currentPlayer),
                                        player1Hand = player1Hand,
                                        player2Hand = player2Hand,
                                        turnCount = if state.currentPlayer == state.players._2 then state.turnCount + 1 else state.turnCount,
                                        selectedHandIndex = None,
                                        selectedPos = None
                                    )
                                    if didLose(tempState, tempState.currentPlayer) then
                                        Seq(Action.Render(tempState.copy(
                                            phase = GamePhase.Finished,
                                            winner = Some(tempState.opponent(tempState.currentPlayer))
                                        )))
                                    else
                                        Seq(Action.Render(tempState))

                        else if (state.board(pos).exists(_.owner == state.currentPlayer))  then
                            Seq(Action.Render(state.copy(selectedPos = Some(pos), selectedHandIndex = None)))

                        else
                            Seq(Action.Render(state)) 

                    case (GamePhase.Playing, Event.ClickHandCard(index)) =>
                        if (index < 0 || index >= state.getHand(userId).length) then
                            Seq(Action.Render(state)) 
                        else 
                            Seq(Action.Render(state.copy(selectedHandIndex = Some(index))))                 

                    case (GamePhase.Playing, Event.PlaceSpecialCard(pos)) =>
                        require(!state.specialCardUsed.contains(userId), "Special card already used")

                        if !state.canUseSpecialCard(userId) then
                            Seq(Action.Alert("You can not use your special card yet!"),Action.Render(state)) 
                        else
                            if !computeValidMoves(state, userId).contains(pos) then
                                Seq(Action.Render(state)) 
                            else
                                val newSpecialCardsUsed = state.specialCardUsed + userId

                                val newTurnCount = if(state.currentPlayer == state.players._2) then state.turnCount + 1 else state.turnCount
                                val newPlayerHand = state.getHand(userId).drop(1)

                                val newBoard = state.board.place(pos, Card(state.specialCards(userId), userId))

                                val tempState = state.copy(
                                    specialCardUsed = newSpecialCardsUsed,
                                    turnCount = newTurnCount,
                                    player1Hand = if userId == state.players._1 then newPlayerHand else state.player1Hand,
                                    player2Hand = if userId == state.players._2 then newPlayerHand else state.player2Hand,
                                    board = newBoard,
                                    selectedPos = None,
                                    selectedHandIndex = None,
                                    currentPlayer = state.opponent(userId)
                                )

                                if didLose(tempState, tempState.currentPlayer) then
                                    Seq(Action.Render(tempState.copy(
                                        phase = GamePhase.Finished,
                                        winner = Some(tempState.opponent(tempState.currentPlayer))
                                    )))
                                else
                                    Seq(Action.Render(tempState))

                    case (GamePhase.Finished, Event.NewGame) =>
                        Seq(Action.Render(init(Seq(state.players._1, state.players._2))))

                    case _ => throw new IllegalArgumentException("Invalid event for the current game phase")

        override def project(state: State)(userId: UserId): View = 
            state.phase match
                case GamePhase.ChoosingSpecial => 
                    val availableCards = availableSpecialCards.toList
                    val iChose = state.specialCards.contains(userId)
                    val opponentChose = state.specialCards.contains(state.opponent(userId))
                    View.ChoosingSpecial(availableCards, iChose, opponentChose)

                case GamePhase.Playing => 
                    val myHand = state.getHand(userId)
                    val opponentHand = state.getHand(state.opponent(userId))
                    val isMyTurn = state.currentPlayer == userId
                    val canUseSpecial = state.canUseSpecialCard(userId)
                    val mySpecialCard = if !state.specialCardUsed.contains(userId) then state.specialCards.get(userId) else None
                    val validMoves: Set[Position] = computeValidMoves(state, userId)
                    
                    View.Playing(
                        board = state.board,
                        myHand = myHand,
                        opponentHand = if !state.specialCardUsed.contains(state.opponent(userId)) then opponentHand.drop(1) else opponentHand,
                        selectedPos = state.selectedPos,
                        selectedHandIndex = state.selectedHandIndex,
                        validMoves = validMoves,
                        isMyTurn = isMyTurn,
                        turnCount = state.turnCount,
                        canUseSpecial = canUseSpecial,
                        mySpecialCard = mySpecialCard
                    )

                case GamePhase.Finished => 
                    View.Finished(state.winner)
        
        private def computeValidMoves(state: State, userId: UserId): Set[Position] = 
            require(state.phase == GamePhase.Playing, "Not in Playing phase")

            if state.currentPlayer == userId then
                (state.selectedPos, state.selectedHandIndex) match
                    case (None, None) => Set.empty

                    case (Some(sourcePos), None) =>
                        if !sourcePos.isValid || state.board.isEmpty(sourcePos) then
                            Set.empty
                        else
                            val card = state.board.cells(sourcePos)
                            if card.owner != userId then 
                                Set.empty
                            else
                                val potentialMoves = state.authorizedMoves(card).flatMap(dir => sourcePos.move(dir))
                                val validTargets = potentialMoves.filter(target =>
                                    state.board(target) match
                                        case Some(targetCard) => targetCard.owner != userId
                                        case None => true
                                )
                                validTargets.filter(target => !state.willBeInCheck(sourcePos, target))

                    case (None, Some(index)) =>
                        val hand = state.getHand(userId)
                        if index < 0 || index >= hand.length then
                            Set.empty
                        else
                            val cardToDrop = hand(index)
                            val emptySpots = state.board.emptyPositions.toSet
                            val structurallyValidDrops = emptySpots.filter(pos =>
                                cardToDrop.cardType match
                                case CardType.Chick =>
                                    if userId == state.players._1 then pos.row != 0 
                                    else pos.row != 3
                                case _ => true
                            )
                            structurallyValidDrops.filter(pos =>
                                val nextBoard = state.board.place(pos, cardToDrop)
                                val nextState = state.copy(board = nextBoard)
                                !nextState.isInCheck(userId)._1
                            )
                    case _ => throw new IllegalArgumentException("Invalid state")
            
            else //if not my turn to play => no moves possible
                Set.empty

        private def hasLegalMoves(state: State, player: UserId): Boolean =
            val boardMoves = state.board.playerPieces(player).exists((startPos, card) =>
                state.authorizedMoves(card).exists(dir =>
                    startPos.move(dir) match
                        case None => false
                        case Some(target) =>
                            val isTargetValid = state.board(target) match
                                case Some(c) => c.owner != player
                                case None => true
                            isTargetValid && !state.willBeInCheck(startPos, target)
                )
            )

            lazy val handMoves = if state.getHand(player).isEmpty then false else 
                val emptySpots = state.board.emptyPositions
                emptySpots.exists(pos =>
                    state.getHand(player).exists(card =>
                        val nextBoard = state.board.place(pos, card)
                        val nextState = state.copy(board = nextBoard)
                        !nextState.isInCheck(player)._1
                    )
                )
            
            boardMoves || handMoves

        private def didLose(state: State, userId: UserId): Boolean =
            require(state.phase == GamePhase.Playing, "Not in playing phase")

            val myLionExists = state.board.findLion(userId).isDefined

            val opponent = state.opponent(userId)
            val oppLionPos = state.board.findLion(opponent)
            val opponentReachedEnd = oppLionPos.exists(pos =>
                if opponent == state.players._1 then pos.row == 0
                else pos.row == 3
            )
            
            !myLionExists || 
                (opponentReachedEnd && !state.isInCheck(opponent)._1) || 
                !hasLegalMoves(state, userId)
