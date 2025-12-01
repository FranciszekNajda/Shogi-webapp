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
                    Obj("type" -> "ChoosingSpecial", 
                    "availableCards" -> Arr(availableCards.map(cardType => encodeCardType(cardType))), 
                    "iChoose" -> Bool(iChose),  
                    "opponentChose" -> Bool(opponentChose)
                    )
                case Playing(board, myHand, opponentHandSize, 
                            selectedPos, selectedHandIndex, validMoves, 
                            isMyTurn, turnCount, canUseSpecial, mySpecialCard) =>
                            ???
                            
                case Finished(winner, iWon) => Obj("type" -> "Finished", "winner" -> Str(winner), "iWon" -> Bool(iWon))
            

        def decode(json: Value): Try[View] =
            Try{
                json("type").str match
                    case "ChoosingSpecial" => ChoosingSpecial(json("availableCards").arr.map(cardType => decodeCardType(cardType.str)).toList,
                                                                json("iChoose").bool,
                                                                json("opponentChose").bool)
                    case "Playing" => ???
                    case "Finished" => Finished(json("winner").str, json("iWon").bool)
                
            }

    def encodeCardType(cardType: CardType): String =
        cardType match
            case CardType.Lion => "Lion"
            case CardType.Elephant => "Elephant"
            case CardType.Giraffe => "Giraffe"
            case CardType.Chick => "Chick"
            case CardType.Chicken => "Chicken"
    
    def decodeCardType(cardType: String): CardType = 
        cardType match
            case "Lion" => CardType.Lion
            case "Elephant" => CardType.Elephant
            case "Giraffe" => CardType.Giraffe
            case "Chick" => CardType.Chick
            case "Chicken" => CardType.Chicken

