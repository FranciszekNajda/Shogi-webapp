package apps.ul2025app84

import cs214.webapp.DecodingException
import cs214.webapp.{AppWire, OptionWire, StringWire, UserId, WireFormat}
import ujson.*

import scala.util.{Failure, Success, Try}

object Wire extends AppWire[Event, View]:
    import Event.*
    import View.*

    override object eventFormat extends WireFormat[Event]:
        override def encode(t: Event): Value =
            t match
                case ChooseSpecialCard(cardType) => Obj("type" -> "ChooseSpecialCard", "cardType" -> encodeCardType(cardType))
                case ClickCell(pos) => Obj("type" -> "ClickCell", "row" -> Num(pos.row), "col" -> Num(pos.col))
                case ClickHandCard(index) => Obj("type" -> "ClickHandCard", "index" -> Num(index))
                case PlaceSpecialCard(pos) => Obj("type" -> "PlaceSpecialCard", "row" -> Num(pos.row), "col" -> Num(pos.col))
                case NewGame => Obj("type" -> "NewGame")
                
        override def decode(json: Value): Try[Event] =
            Try {
                json("type").str match
                    case "ChooseSpecialCard" => ChooseSpecialCard(decodeCardType(json("cardType").str))
                    case "ClickCell" => ClickCell(Position(json("row").num.toInt, json("col").num.toInt))
                    case "ClickHandCard" => ClickHandCard(json("index").num.toInt)
                    case "PlaceSpecialCard" => PlaceSpecialCard(Position(json("row").num.toInt, json("col").num.toInt))
                    case "NewGame" => NewGame     
            }

    override object viewFormat extends WireFormat[View]:
        def encode(t: View): Value =
            t match
                case ChoosingSpecial(availableCards, iChose, opponentChose) => 
                    Obj(
                        "type" -> "ChoosingSpecial", 
                        "availableCards" -> Arr.from(availableCards.map(encodeCardType)), 
                        "iChose" -> Bool(iChose),  
                        "opponentChose" -> Bool(opponentChose)
                    )

                // FIX: Added opponentHasUnusedSpecial and isMyLionInCheck to pattern
                case Playing(board, myHand, opponentHand, 
                            selectedPos, selectedHandIndex, validMoves, 
                            isMyTurn, turnCount, canUseSpecial, mySpecialCard,
                            opponentHasUnusedSpecial, isMyLionInCheck) =>
                    Obj(
                        "type" -> "Playing", 
                        "board" -> encodeBoard(board), 
                        "myHand" -> Arr.from(myHand.map(encodeCard)),
                        "opponentHand" -> Arr.from(opponentHand.map(encodeCard)),
                        "selectedPos" -> selectedPos.map(p => Obj("row" -> Num(p.row), "col" -> Num(p.col))).getOrElse(Null),
                        "selectedHandIndex" -> selectedHandIndex.map(Num(_)).getOrElse(Null),
                        "validMoves" -> Arr.from(validMoves.map(pos => Obj("row" -> Num(pos.row), "col" -> Num(pos.col)))),
                        "isMyTurn" -> Bool(isMyTurn),
                        "turnCount" -> Num(turnCount),
                        "canUseSpecial" -> Bool(canUseSpecial),
                        "mySpecialCard" -> mySpecialCard.map(encodeCardType).getOrElse(Null),
                        "opponentHasUnusedSpecial" -> Bool(opponentHasUnusedSpecial),
                        "isMyLionInCheck" -> Bool(isMyLionInCheck)
                    )

                case Finished(winner) => 
                    Obj("type" -> "Finished", "winner" -> winner.map(Str(_)).getOrElse(Null))
            

        def decode(json: Value): Try[View] =
            Try {
                json("type").str match
                    case "ChoosingSpecial" => 
                        ChoosingSpecial(
                            json("availableCards").arr.map(cardType => decodeCardType(cardType.str)).toList,
                            json("iChose").bool,
                            json("opponentChose").bool
                        )

                    case "Playing" => 
                        Playing(
                            decodeBoard(json("board")), 
                            json("myHand").arr.map(decodeCard).toList, 
                            json("opponentHand").arr.map(decodeCard).toList,
                            if json("selectedPos").isNull then None 
                            else Some(Position(json("selectedPos")("row").num.toInt, json("selectedPos")("col").num.toInt)),
                            if json("selectedHandIndex").isNull then None
                            else Some(json("selectedHandIndex").num.toInt),
                            json("validMoves").arr.map(pos => Position(pos("row").num.toInt, pos("col").num.toInt)).toSet,
                            json("isMyTurn").bool,
                            json("turnCount").num.toInt,
                            json("canUseSpecial").bool,
                            // FIX: Added missing closing parenthesis and comma
                            if json("mySpecialCard").isNull then None
                            else Some(decodeCardType(json("mySpecialCard").str)),
                            json("opponentHasUnusedSpecial").bool,
                            json("isMyLionInCheck").bool
                        )

                    case "Finished" => 
                        Finished(if json("winner").isNull then None else Some(json("winner").str))
            }

    def encodeCardType(cardType: CardType): Str =
        cardType match
            case CardType.Lion => Str("Lion")
            case CardType.Elephant => Str("Elephant")
            case CardType.Giraffe => Str("Giraffe")
            case CardType.Chick => Str("Chick")
            case CardType.Chicken => Str("Chicken")
    
    def decodeCardType(cardType: String): CardType = 
        cardType match
            case "Lion" => CardType.Lion
            case "Elephant" => CardType.Elephant
            case "Giraffe" => CardType.Giraffe
            case "Chick" => CardType.Chick
            case "Chicken" => CardType.Chicken
            case other => throw new DecodingException(s"Unknown card type: $other")

    def encodeCard(card: Card): Obj = 
        Obj("cardType" -> encodeCardType(card.cardType), "userId" -> Str(card.owner))

    def decodeCard(jsonCard: Value): Card = 
        Card(decodeCardType(jsonCard("cardType").str), jsonCard("userId").str)
        
    def encodeBoard(board: Board): Arr = 
        val sortedCells = board.cells.toSeq.sortBy((pos, _) => (pos.row, pos.col))
        Arr.from(sortedCells.map((pos, card) => 
            Obj("row" -> Num(pos.row), "col" -> Num(pos.col), "card" -> encodeCard(card))))

    def decodeBoard(jsonBoard: Value): Board = 
        Board(jsonBoard.arr.map(cell => 
            (Position(cell("row").num.toInt, cell("col").num.toInt), decodeCard(cell("card"))))
            .toMap)