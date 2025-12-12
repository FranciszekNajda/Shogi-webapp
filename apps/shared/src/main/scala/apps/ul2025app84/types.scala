package apps.ul2025app84

import cs214.webapp.UserId
import apps.ul2025app84.Position.safe

// ============== CARD TYPES ==============

enum CardType:
  case Lion
  case Elephant
  case Giraffe
  case Chick
  case Chicken

enum Direction:
  case N, NE, E, SE, S, SW, W, NW

case class Card(cardType: CardType, owner: UserId):
  def promote: Card =
    require(cardType == CardType.Chick, "Only Chick can be promoted")
    copy(cardType = CardType.Chicken)

  def demote: Card =
    require(cardType == CardType.Chicken, "Only Chicken can be demoted")
    copy(cardType = CardType.Chick)

  def canPromote: Boolean = cardType == CardType.Chick
  def canDemote: Boolean = cardType == CardType.Chicken

// ============== BOARD ==============

case class Position(row: Int, col: Int):
  require(row >= 0 && row < 4, s"Row must be 0-3, got $row")
  require(col >= 0 && col < 3, s"Col must be 0-2, got $col")

  def isValid: Boolean = row >= 0 && row < 4 && col >= 0 && col < 3

  def move(dir: Direction): Option[Position] = dir match
    case Direction.N  => Position.safe(row - 1, col)
    case Direction.S  => Position.safe(row + 1, col)
    case Direction.E  => Position.safe(row, col + 1)
    case Direction.W  => Position.safe(row, col - 1)
    case Direction.NE => Position.safe(row - 1, col + 1)
    case Direction.NW => Position.safe(row - 1, col - 1)
    case Direction.SE => Position.safe(row + 1, col + 1)
    case Direction.SW => Position.safe(row + 1, col - 1)

object Position:
  def safe(row: Int, col: Int): Option[Position] =
    if row >= 0 && row < 4 && col >= 0 && col < 3 then Some(Position(row, col))
    else None

case class Board(cells: Map[Position, Card]):
  
  def apply(pos: Position): Option[Card] = 
    cells.get(pos)

  def isEmpty(pos: Position): Boolean = 
    !cells.contains(pos)

  def place(pos: Position, card: Card): Board = 
    require(isEmpty(pos), s"Position $pos is not empty")
    Board(cells + (pos -> card))

  def remove(pos: Position): Board = 
    require(cells.contains(pos), s"No card at position $pos")
    Board(cells - pos)

  def move(from: Position, to: Position): Board =
    require(cells.contains(from), s"No card at position $from")
    val card = cells(from)
    card.cardType match
      case CardType.Chick => 
        if to.row == 0 || to.row == 3 then
          Board(cells - from + (to -> card.promote))
        else
          Board(cells - from + (to -> card))
      case _ => Board(cells - from + (to -> card))
    
    
  
  def emptyPositions: List[Position] =
    (for r <- 0 until 4; c <- 0 until 3 if isEmpty(Position(r, c)) yield Position(r, c)).toList

  def findLion(owner: UserId): Option[Position] =
    cells.collectFirst { case (pos, card) if card.owner == owner && card.cardType == CardType.Lion => pos }

  def playerPieces(owner: UserId): Map[Position, Card] =
    cells.filter((_, card) => card.owner == owner)

  def neighbourCards(pos: Position): Map[Position, Card] =
    val directions = List((-1, 0), (1, 0), (0, -1), (0, 1),(-1, -1), (-1, 1), (1, -1), (1, 1))
    directions
      .flatMap((dr, dc) => Position.safe(pos.row + dr, pos.col + dc))
      .flatMap(p => cells.get(p).map(card => (p, card)))
      .toMap

object Board:
  def initial(player1: UserId, player2: UserId): Board =
    require(player1 != player2, "Players must be different")
    Board(Map(
      Position(0, 0) -> Card(CardType.Giraffe, player2),
      Position(0, 1) -> Card(CardType.Lion, player2),
      Position(0, 2) -> Card(CardType.Elephant, player2),
      Position(1, 1) -> Card(CardType.Chick, player2),
      
      Position(2, 1) -> Card(CardType.Chick, player1),
      Position(3, 0) -> Card(CardType.Elephant, player1),
      Position(3, 1) -> Card(CardType.Lion, player1),
      Position(3, 2) -> Card(CardType.Giraffe, player1)
    ))

// ============== GAME PHASE ==============

enum GamePhase:
  case ChoosingSpecial
  case Playing
  case Finished

// ============== EVENTS ==============

enum Event:
  case ChooseSpecialCard(cardType: CardType)
  case ClickCell(pos: Position)
  case ClickHandCard(index: Int)
  case NewGame

// ============== STATE ==============

case class State(
  board: Board,
  players: (UserId, UserId),
  currentPlayer: UserId,
  player1Hand: List[Card],
  player2Hand: List[Card],
  selectedPos: Option[Position],
  selectedHandIndex: Option[Int],
  turnCount: Int,
  specialCards: Map[UserId, CardType],
  specialCardUsed: Set[UserId],
  phase: GamePhase,
  winner: Option[UserId],
  player1TimeMs: Long,
  player2TimeMs: Long
):
  
  def getHand(player: UserId): List[Card] =
    require(player == players._1 || player == players._2, "Invalid player")
    if player == players._1 then player1Hand else player2Hand

  def opponent(player: UserId): UserId =
    require(player == players._1 || player == players._2, "Invalid player")
    if player == players._1 then players._2 else players._1

  def canUseSpecialCard(player: UserId): Boolean =
    require(player == players._1 || player == players._2, "Invalid player")
    turnCount >= 2 && 
    specialCards.contains(player) && 
    !specialCardUsed.contains(player)

  def isPlayer(userId: UserId): Boolean =
    userId == players._1 || userId == players._2

  def authorizedMoves(card: Card): Set[Direction] = 
    card.cardType match
      case CardType.Lion     => Set(Direction.N, Direction.NE, Direction.E, Direction.SE, Direction.S, Direction.SW, Direction.W, Direction.NW)
      case CardType.Elephant => Set(Direction.NE, Direction.SE, Direction.SW, Direction.NW)
      case CardType.Giraffe  => Set(Direction.N, Direction.E, Direction.S, Direction.W)
      case CardType.Chick    => if card.owner == players._1 then Set(Direction.N) else Set(Direction.S)
      case CardType.Chicken  => 
        if card.owner == players._1 then 
          Set(Direction.N, Direction.E, Direction.S, Direction.W, Direction.NE, Direction.NW)
        else 
          Set(Direction.N, Direction.E, Direction.S, Direction.W, Direction.SE, Direction.SW)

  def isInCheck(userId: UserId): (Boolean, Map[Position, Card]) = 
    require(userId == players._1 || userId == players._2, "Invalid player")
    require(phase == GamePhase.Playing, "Not in playing phase")

    val opponent = if players._1 == userId then players._2 else players._1
    val lionPosOpt = board.findLion(userId)
    lionPosOpt match
      case Some(lionPos) => 
        val opponentPos = board.playerPieces(opponent)
        val neighbourOppsCards = board.neighbourCards(lionPos).filter((_, card) => card.owner == opponent)
        val checkingCards = neighbourOppsCards.filter((pos, card) => authorizedMoves(card).flatMap(dir => pos.move(dir)).contains(lionPos))
        if checkingCards.isEmpty then (false, Map.empty) else (true, checkingCards)
      case None => (false, Map.empty)

  def willBeInCheck(from: Position, to: Position): Boolean =
    require(board.cells.contains(from), s"No available cards at $from")
    val cardToMove = board.cells(from)

    val nextCells = board.cells - from + (to -> cardToMove)
    val nextBoard = board.copy(cells = nextCells)

    val nextState = this.copy(board = nextBoard)

    nextState.isInCheck(cardToMove.owner)._1
  
  def getTimeMs(player: UserId): Long =
    require(player == players._1 || player == players._2, "Invalid player")
    if player == players._1 then player1TimeMs else player2TimeMs

  def updateTime(player: UserId, newTime: Long): State =
    require(player == players._1 || player == players._2, "Invalid player")
    if player == players._1 then copy(player1TimeMs = newTime)
    else copy(player2TimeMs = newTime)

// ============== VIEW ==============

enum View:
  case ChoosingSpecial(
    availableCards: List[CardType],
    iChose: Boolean,
    opponentChose: Boolean
  )

  case Playing(
    board: Board,
    myHand: List[Card],
    opponentHand: List[Card],
    selectedPos: Option[Position],
    selectedHandIndex: Option[Int],
    validMoves: Set[Position],
    isMyTurn: Boolean,
    turnCount: Int,
    canUseSpecial: Boolean,
    mySpecialCard: Option[CardType],
    myTimeMs: Long,
    opponentTimeMs: Long,
    opponentHasUnusedSpecial: Boolean,
    isMyLionInCheck: Boolean,
    playerIds: List[UserId]
  )

  case Finished(winner: Option[UserId])