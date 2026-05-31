package apps.ul2025app11

import cs214.webapp.UserId
import scala.util.Random

/** Standard playing card suits */
enum Suit: 
    case Hearts, Diamonds, Clubs, Spades

/** Card values including face cards and numbered cards */
enum Values:
    case Ace, King, Queen, Jack
    case Number(v: Int)

/**
 * Special card types that modify the game according to our rules:
    Saboteur: Forces target player to hit, while the person 
    obtaining the saboteur stands
    WildAce: Random value between 5-11 instead of standard Ace
    Vanguard: Provides shield protection should the hand win
    Normal: Standard card with no special effects
*/
enum CardType:
    case Saboteur, WildAce, Vanguard, Normal

/**
Action tags indicating what actions are currently available to a player.
Used to populate possibleActions in View.
*/
enum ActionTag:
    case CanBet
    case CanHit
    case CanStand
    case CanTarget
    case CanChooseSaboteurTarget
    case CanDecideRematch

/**
Game phases representing the flow of each round:
Start → Betting → Targeting → Dealing → SaboteurTargeting (if Saboteur is involved) 
Betting -> Targeting -> .... (if one player remains alive) -> GameOver
*/
enum GamePhase:
  case Start
  case Betting
  case Targeting
  case Dealing
  case SaboteurTargeting
  case GameOver

/**
 * The results of the round once the Dealer's hand is revealed
 * Win - If the player's hand is strictly bigger than the dealer's
 * Lose - If the player's hand is strictly smaller than the dealer's
 * Push - Tied with dealer
 * Bust - If the hand exceeds 21
*/
enum RoundResult:
    case Win, Lose, Push, Bust

/**
 * The possible actions a player can take
 * Hit - to draw another card from the deck
 * Stand - to stop drawing from the deck and go to the next player
*/
enum PlayerAction:
    case Hit, Stand

/**
 * Represents a single playing card.
 * @param suit The card's suit
 * @param value The card's face value
 * @param typeCard Special type (Normal, Saboteur, WildAce, or Vanguard)
*/
case class Cards(
    suit: Suit,
    value: Values,
    typeCard: CardType
)

/** Collection of cards (used for dealer's deck) */
type Deck = List[Cards]

/** Cards held by a player or dealer */
type Hand = List[Cards]

/** Represents a player in the game.
 * @param userId Unique identifier for the player
 * @param targetPlayer The opponent this player is attacking (selected during Targeting phase)
 * @param hp Current health points (eliminated when reaches 0)
 * @param isReady Whether player is ready to start the round
 * @param isStanding True if player has chosen to Stand (no more cards)
 * @param betAmountHp HP wagered this round (determines damage dealt/received)
 * @param currentHand Cards currently in player's hand
 * @param totalPlayerHandScore Sum of card values in hand
 * @param playerAction Last action taken (Hit or Stand)
 * @param hasVanguardShield True if protected by Vanguard card (blocks one attack)
 * @param isSabotaged True if hit by Saboteur (must redraw next round)
 * @param tookDamage True if player took damage this round
 * @param lastRoundResult Outcome of previous round (Win/Lose/Push/Bust)
 * @param rematchDecision Player's vote to continue playing (Some(true/false) or None)
*/
case class Player(
    userId: UserId,
    targetPlayer: Option[UserId],
    hp: Int,
    isReady: Boolean,
    isStanding: Boolean,
    betAmountHp: Int,
    currentHand: Hand,
    totalPlayerHandScore: Int,
    playerAction: Option[PlayerAction],
    hasVanguardShield: Boolean,
    isSabotaged: Boolean,
    tookDamage: Boolean,
    lastRoundResult: Option[RoundResult],
    rematchDecision: Option[Boolean]
)
   
/** Represents the dealer (house) in the game.
 * @param masterDeck All cards available for dealing
 * @param currentHand Dealer's current hand
 * @param totalDealerHandScrore Sum of dealer's card values
 * @param dealerIsBusted True if dealer exceeded 21
*/
case class Dealer(
    masterDeck: List[Cards],
    currentHand: Hand,
    totalDealerHandScrore: Int,
    dealerIsBusted: Boolean
)

/**
 * Events representing player actions and game occurrences.
 * These are processed to update game state.
*/
enum Event:
    case Hit (hits: Boolean)
    case Stand (stands: Boolean)
    case PlaceBet (placesBet: Boolean, betAmount: Int)
    case WildAceEvent (hasWildAce: Boolean, randomisedValue: Int = Random().between(5, 12))
    case SaboteurTargetChosen(targetId: UserId)
    case VanguardEvent (hasVanguard: Boolean)
    case Attack (opponent: Player)
    case AcknowledgeNextRound
    case GameOverDecision(rematch: Boolean)
    case NothingHappens

/**
 * The view of the game state.
 * Contains only information the player should see.
 * @param yourPlayerView Complete state of the current player
 * @param opponentView List of opponents (may have hidden information)
 * @param dealerView Current dealer state
 * @param possibleActions Set of actions currently available to this player
 * @param currentPhase Current game phase
 * @param isYourTurn True if it's this player's turn
 * @param roundNumber Current round number
 * @param roundSummary Summary of completed round (if available)
*/
case class View(
    yourPlayerView: Player,
    opponentView: List[Player],
    dealerView: Dealer,
    possibleActions: Set[ActionTag],
    currentPhase: GamePhase,
    isYourTurn: Boolean,
    roundNumber: Int,
    roundSummary: Option[RoundSummaryView]
)

/**
 * Data about a completed round (server-side).
 * @param roundNumber Which round just completed
 * @param winners Players who beat the dealer
 * @param eliminated Players reduced to 0 HP
 * @param dealerHand Dealer's final hand (revealed after round)
 * @param dealerScore Dealer's final score
 * @param dealerBusted Whether dealer exceeded 21
*/
case class RoundSummaryData(
    roundNumber: Int,
    winners: List[UserId],
    eliminated: List[UserId],
    dealerHand: Hand,
    dealerScore: Int,
    dealerBusted: Boolean
)

/**
 * Player's view of round summary.
 * Includes acknowledgment tracking.
 * @param acknowledged Whether this player has confirmed they've seen the results
*/
case class RoundSummaryView(
    roundNumber: Int,
    winners: List[UserId],
    eliminated: List[UserId],
    dealerHand: Hand,
    dealerScore: Int,
    dealerBusted: Boolean,
    acknowledged: Boolean
)

/**
 * Complete game state (server-side).
 * @param phase Current game phase
 * @param players All active players
 * @param dealer Dealer state
 * @param currentPlayer Player whose turn it is
 * @param dealingOrder Sequence determining turn order
 * @param pendingSaboteur Player who needs to choose sabotage target (deprecated, use pendingSaboteurs)
 * @param pendingSaboteurs Queue of players who need to choose sabotage targets
 * @param roundNumber Current round number (starts at 1)
 * @param roundSummary Data about the completed round
 * @param roundSummaryAck Set of players who have acknowledged the round summary
*/
case class GameState(
    phase: GamePhase,
    players: List[Player],
    dealer: Dealer,
    currentPlayer: Player,
    dealingOrder: Seq[Player],
    pendingSaboteur: Option[UserId],
    pendingSaboteurs: List[UserId] = List(),
    roundNumber: Int = 1,
    roundSummary: Option[RoundSummaryData] = None,
    roundSummaryAck: Set[UserId] = Set()
)

/** Type alias for game state */
type State = GameState
