package apps.ul2025app11

import cs214.webapp.*
import cs214.webapp.DecodingException

import scala.util.{Try, Success, Failure}
import ujson.*

/**
 * Wire protocol for serializing/deserializing game events and views.
 * Handles conversion between Scala types and JSON for client-server communication.
 */
object Wire extends AppWire[Event, View]:

  import Event.*

  /**
   * Serialization format for Player objects.
   * Converts Player case class to/from JSON representation.
   */
  object playerFormat extends WireFormat[Player]:

    /**
     * Encodes a Player to JSON.
     * @param p The player to encode
     * @return JSON object containing all player fields
     */
    def encode(p: Player): Value =
      Obj(
        "player" -> Str(p.userId),
        "targetedPlayer" -> (p.targetPlayer match
          case Some(id) => Str(id)
          case None     => Null
        ),
        "playerHp" -> Num(p.hp),
        "isReady" -> Bool(p.isReady),
        "isStanding" -> Bool(p.isStanding),
        "bettedHpAmount" -> Num(p.betAmountHp),
        "currentPlayerHand" -> handFormat.encode(p.currentHand),
        "totalPlayerHandScore" -> Num(p.totalPlayerHandScore),
        "playerAction" ->
          (p.playerAction match
            case Some(PlayerAction.Hit)  => Str("Hit")
            case Some(PlayerAction.Stand) => Str("Stand")
            case None => Null
          ),
        "hasVanguardShield" -> Bool(p.hasVanguardShield),
        "isSabotaged" -> Bool(p.isSabotaged),
        "tookDamage" -> Bool(p.tookDamage),
        "lastRoundResult" ->
          (p.lastRoundResult match
            case Some(RoundResult.Win)  => Str("Win")
            case Some(RoundResult.Lose) => Str("Lose")
            case Some(RoundResult.Push) => Str("Push")
            case Some(RoundResult.Bust) => Str("Bust")
            case None => Null
          ),
        "rematchDecision" ->
          (p.rematchDecision match
            case Some(true)  => Str("Rematch")
            case Some(false) => Str("Quit")
            case None        => Null
          )
      )

     /**
     * Decodes a Player from JSON.
     * @param json JSON object containing player data
     * @return Try[Player] - Success with Player or Failure with exception
     */
    def decode(json: Value): Try[Player] = Try {
      Player(
        userId = json("player").str,
        targetPlayer =
          if json("targetedPlayer").isNull then None
          else Some(json("targetedPlayer").str),
        hp = json("playerHp").num.toInt,
        isReady = json("isReady").bool,
        isStanding = json("isStanding").bool,
        betAmountHp = json("bettedHpAmount").num.toInt,
        currentHand = handFormat.decode(json("currentPlayerHand")).get,
        totalPlayerHandScore = json("totalPlayerHandScore").num.toInt,
        playerAction =
          json("playerAction") match
            case Null => None
            case v =>
              Some(v.str match
                case "Hit"  => PlayerAction.Hit
                case "Stand" => PlayerAction.Stand
              ),
        hasVanguardShield = json("hasVanguardShield").bool,
        isSabotaged = json("isSabotaged").bool,
        tookDamage = json("tookDamage").bool,
        lastRoundResult =
          json("lastRoundResult") match
            case Null => None
            case v =>
              Some(v.str match
                case "Win"  => RoundResult.Win
                case "Lose" => RoundResult.Lose
                case "Push" => RoundResult.Push
                case "Bust" => RoundResult.Bust
              ),
        rematchDecision =
          json.obj.get("rematchDecision") match
            case Some(Null) | None => None
            case Some(v) =>
              Some(v.str match
                case "Rematch" => true
                case "Quit"    => false
              )
      )
    }

  /**
   * Serialization format for Suit enum.
   * Simple string representation (e.g., "Hearts", "Diamonds").
   */
  object suitFormat extends WireFormat[Suit]:
    def encode(s: Suit): Value = Str(s.toString)
    def decode(json: Value): Try[Suit] = Try {
      json.str match
        case "Hearts"   => Suit.Hearts
        case "Diamonds" => Suit.Diamonds
        case "Clubs"    => Suit.Clubs
        case "Spades"   => Suit.Spades
    }

  /**
   * Serialization format for Values enum.
   * Face cards encoded as strings, numbered cards as objects with "Number" field.
   */
  object valuesFormat extends WireFormat[Values]:
    def encode(v: Values): Value = v match
      case Values.Ace        => Str("Ace")
      case Values.King       => Str("King")
      case Values.Queen      => Str("Queen")
      case Values.Jack       => Str("Jack")
      case Values.Number(n)  => Obj("Number" -> Num(n))

    def decode(json: Value): Try[Values] = Try {
      json match
        case Str(s) =>
          s match
            case "Ace"   => Values.Ace
            case "King"  => Values.King
            case "Queen" => Values.Queen
            case "Jack"  => Values.Jack
            case _ => throw new IllegalArgumentException(s"Unknown card value string: $s")
        case obj: Obj =>
          Values.Number(obj("Number").num.toInt)
        
        case _ => throw new IllegalArgumentException(s"Invalid JSON for Values: $json")
    }

  /**
   * Serialization format for CardType enum.
   * Simple string representation (e.g., "Saboteur", "WildAce", "Vanguard", "Normal").
   */
  object cardTypeFormat extends WireFormat[CardType]:
    def encode(c: CardType): Value = Str(c.toString)
    def decode(json: Value): Try[CardType] = Try {
      json.str match
        case "Saboteur" => CardType.Saboteur
        case "WildAce"  => CardType.WildAce
        case "Vanguard" => CardType.Vanguard
        case "Normal"   => CardType.Normal
    }

  /**
   * Serialization format for Cards (individual card).
   * Encoded as object with suit, value, and typeCard fields.
   */
  object cardFormat extends WireFormat[Cards]:
    def encode(c: Cards): Value =
      Obj(
        "suit" -> suitFormat.encode(c.suit),
        "value" -> valuesFormat.encode(c.value),
        "typeCard" -> cardTypeFormat.encode(c.typeCard)
      )

    def decode(json: Value): Try[Cards] = Try {
      Cards(
        suitFormat.decode(json("suit")).get,
        valuesFormat.decode(json("value")).get,
        cardTypeFormat.decode(json("typeCard")).get
      )
    }

  /**
   * Serialization format for Hand (list of cards).
   * Encoded as JSON array of card objects.
   */
  object handFormat extends WireFormat[Hand]:
    def encode(h: Hand): Value = Arr(h.map(cardFormat.encode)*)
    def decode(json: Value): Try[Hand] = Try {
      json.arr.map(cardFormat.decode(_).get).toList
    }

  /**
   * Serialization format for Event enum.
   * Each event type has a distinct "event" tag and associated data fields.
   */
  object eventFormat extends WireFormat[Event]:

    /**
     * Encodes an Event to JSON.
     * Each event type is represented with an "event" field indicating the type,
     * plus additional fields for event-specific data.
     * @param ev The event to encode
     * @return JSON object containing the event fields
     */
    def encode(ev: Event): Value = ev match
      case Hit(hits) =>
        Obj("event" -> Str("PlayerHits"), "isHitting" -> Bool(hits))

      case Stand(stands) =>
        Obj("event" -> Str("PlayerStands"), "isStanding" -> Bool(stands))

      case PlaceBet(flag, amount) =>
        Obj(
          "event" -> Str("PlayerPlacesBet"),
          "isPlacingBet" -> Bool(flag),
          "bettingAmount" -> Num(amount)
        )

      case WildAceEvent(has, value) =>
        Obj(
          "event" -> Str("PlayerHasWildAce"),
          "hasWildAce" -> Bool(has),
          "randomisedValue" -> Num(value)
        )

      case SaboteurTargetChosen(id) =>
        Obj(
          "event" -> Str("PlayerHasSaboteurAndTargetChosen"),
          "targetOpponent" -> Str(id)
        )

      case VanguardEvent(b) =>
        Obj("event" -> Str("PlayerHasVanguardInHand"), "hasVanguard" -> Bool(b))

      case Attack(opponent) =>
        Obj(
          "event" -> Str("PlayerIsAttacking"),
          "opponentChosen" -> playerFormat.encode(opponent)
        )

      case AcknowledgeNextRound =>
        Obj("event" -> Str("PlayerAcknowledgesNextRound"))

      case GameOverDecision(rematch) =>
        Obj(
          "event" -> Str("PlayerRematchDecision"),
          "wantsRematch" -> Bool(rematch)
        )

      case NothingHappens => 
        Obj(
          "event" -> Str("NothingHappens")
        )

    /**
     * Decodes an Event from JSON.
     * Uses the "event" field to determine which event type to construct.
     * @param json The event json object to decode
     * @return Success or Failure on the valid Event
     */
    def decode(json: Value): Try[Event] = Try {
      json("event").str match
        case "PlayerHits" =>
          Hit(json("isHitting").bool)

        case "PlayerStands" =>
          Stand(json("isStanding").bool)

        case "PlayerPlacesBet" =>
          PlaceBet(json("isPlacingBet").bool, json("bettingAmount").num.toInt)

        case "PlayerHasWildAce" =>
          WildAceEvent(
            json("hasWildAce").bool,
            json("randomisedValue").num.toInt
          )

        case "PlayerHasSaboteurAndTargetChosen" =>
          SaboteurTargetChosen(json("targetOpponent").str)

        case "PlayerHasVanguardInHand" =>
          VanguardEvent(json("hasVanguard").bool)

        case "PlayerIsAttacking" =>
          Attack(playerFormat.decode(json("opponentChosen")).get)

        case "PlayerAcknowledgesNextRound" =>
          AcknowledgeNextRound
        
        case "PlayerRematchDecision" =>
          GameOverDecision(json("wantsRematch").bool)
        
        case "NothingHappens" => NothingHappens
    }

  /**
   * Serialization format for ActionTag enum.
   * Simple string representation (e.g., "CanBet", "CanHit").
   */
  object actionTagFormat extends WireFormat[ActionTag]:
    def encode(t: ActionTag): Value = Str(t.toString)

    def decode(json: Value): Try[ActionTag] = Try {
        json.str match
            case "CanBet" => ActionTag.CanBet
            case "CanHit" => ActionTag.CanHit
            case "CanStand" => ActionTag.CanStand
            case "CanTarget" => ActionTag.CanTarget
            case "CanChooseSaboteurTarget" => ActionTag.CanChooseSaboteurTarget
            case "CanDecideRematch" => ActionTag.CanDecideRematch
    }

  /**
   * Serialization format for View (player's view of game state).
   * Contains the player's own state, opponent states, dealer state,
   * available actions, current phase, and optional round summary.
   */
  object viewFormat extends WireFormat[View]:

    /**
     * Encodes a View to JSON.
     * Includes nested encoding of player, dealer, and round summary data.
     */
    def encode(v: View): Value =
      Obj(
        "yourPlayer" -> playerFormat.encode(v.yourPlayerView),
        "opponentView" -> Arr(v.opponentView.map(playerFormat.encode)*),
        "dealerView" ->
          Obj(
            "masterDeck" -> Arr(v.dealerView.masterDeck.map(cardFormat.encode)*),
            "currentDealerHand" -> handFormat.encode(v.dealerView.currentHand),
            "totalDealerHandScore" -> Num(v.dealerView.totalDealerHandScrore),
            "dealerIsBusted" -> Bool(v.dealerView.dealerIsBusted)
          ),
        "possibleActions" -> Arr(v.possibleActions.toSeq.map(actionTagFormat.encode)*),
        "currentPhase" -> Str(v.currentPhase.toString),
        "isYourTurn" -> Bool(v.isYourTurn),
        "roundNumber" -> Num(v.roundNumber),
        "roundSummary" ->
          (v.roundSummary match
            case Some(summary) =>
              Obj(
                "roundNumber" -> Num(summary.roundNumber),
                "winners" -> Arr(summary.winners.map(Str(_))*),
                "eliminated" -> Arr(summary.eliminated.map(Str(_))*),
                "dealerHand" -> handFormat.encode(summary.dealerHand),
                "dealerScore" -> Num(summary.dealerScore),
                "dealerBusted" -> Bool(summary.dealerBusted),
                "acknowledged" -> Bool(summary.acknowledged)
              )
            case None => Null
          )
      )

    /**
     * Decodes a View from JSON.
     * Reconstructs the complete view including all nested objects.
     * @param json JSON object containing view data
     * @return Try[View] - Success with View or Failure with exception
     */
    def decode(json: Value): Try[View] = Try {
      // Decode dealer state
      val dealerJson = json("dealerView")

      val dealer = Dealer(
        masterDeck = dealerJson("masterDeck").arr.map(cardFormat.decode(_).get).toList,
        currentHand = handFormat.decode(dealerJson("currentDealerHand")).get,
        totalDealerHandScrore = dealerJson("totalDealerHandScore").num.toInt,
        dealerIsBusted = dealerJson("dealerIsBusted").bool
      )

      // Decode optional round summary
      val summaryJsonOpt = json.obj.get("roundSummary")
      val summaryView =
        summaryJsonOpt match
          case Some(value) if !value.isNull =>
            Some(
              RoundSummaryView(
                roundNumber = value("roundNumber").num.toInt,
                winners = value("winners").arr.map(_.str).toList,
                eliminated = value("eliminated").arr.map(_.str).toList,
                dealerHand = handFormat.decode(value("dealerHand")).get,
                dealerScore = value("dealerScore").num.toInt,
                dealerBusted = value("dealerBusted").bool,
                acknowledged = value("acknowledged").bool
              )
            )
          case _ => None

      // Construct complete View
      View(
        yourPlayerView = playerFormat.decode(json("yourPlayer")).get,
        opponentView = json("opponentView").arr.map(playerFormat.decode(_).get).toList,
        dealerView = dealer,
        possibleActions =
        json("possibleActions").arr
            .map(actionTagFormat.decode(_).get)
            .toSet,
        currentPhase = {
          json("currentPhase").str match
            case "Start"             => GamePhase.Start
            case "Betting"           => GamePhase.Betting
            case "Targeting"         => GamePhase.Targeting
            case "Dealing"           => GamePhase.Dealing
            case "SaboteurTargeting" => GamePhase.SaboteurTargeting
            case "GameOver"          => GamePhase.GameOver
            case other               => throw new IllegalArgumentException(s"Unknown phase received: $other")
        },
        isYourTurn = json("isYourTurn").bool,
        roundNumber = json("roundNumber").num.toInt,
        roundSummary = summaryView
      )
    }
