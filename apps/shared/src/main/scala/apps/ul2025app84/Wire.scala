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
        case ChooseSpecialCard(cardType) => 
            cardType match
                case CardType.Lion => Obj("type" -> "ChooseSpecialCard", "cardType" -> "Lion")
                case CardType.Elephant => Obj("type" -> "ChooseSpecialCard", "cardType" -> "Elephant")
                case CardType.Giraffe => Obj("type" -> "ChooseSpecialCard", "cardType" -> "Giraffe")
                case CardType.Chick => Obj("type" -> "ChooseSpecialCard", "cardType" -> "Chick")
                case CardType.Chicken => Obj("type" -> "ChooseSpecialCard", "cardType" -> "Chicken")
        case ClickCell(pos) => Obj("type" -> "ClickCell", "row" -> Num(pos.row), "col" -> Num(pos.col))
        case ClickHandCard(index) => Obj("type" -> "ClickHandCard", "index" -> Num(index))
        case PlaceSpecialCard(pos) => Obj("type" -> "PlaceSpecialCard", "row" -> Num(pos.row), "col" -> Num(pos.col))
        case NewGame => Obj("type" -> "NewGame")
            
    override def decode(json: Value): Try[Event] =
      Try {
        json("type").str match
            case "ChooseSpecialCard" => 
                json("cardType").str match
                    case "Lion" => ChooseSpecialCard(CardType.Lion)
                    case "Elephant" => ChooseSpecialCard(CardType.Elephant)
                    case "Giraffe" => ChooseSpecialCard(CardType.Giraffe)
                    case "Chick" => ChooseSpecialCard(CardType.Chick)
                    case "Chicken" => ChooseSpecialCard(CardType.Chicken)
            case "ClickCell" => ClickCell(Position(json("row").num.toInt, json("col").num.toInt))
            case "ClickHandCard" => ClickHandCard(json("index").num.toInt)
            case "PlaceSpecialCard" => PlaceSpecialCard(Position(json("row").num.toInt, json("col").num.toInt))
            case "NewGame" => NewGame     
      }

  override object viewFormat extends WireFormat[View]:
    def encode(t: View): Value =
      ???

    def decode(json: Value): Try[View] =
      ???