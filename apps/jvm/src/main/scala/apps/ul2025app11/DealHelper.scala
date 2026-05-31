package apps.ul2025app11

import cs214.webapp.*
import cs214.webapp.server.{StateMachine}
import ujson.Value

import scala.annotation.unused
import scala.util.{Random, Try, Success, Failure}
import scala.annotation.targetName
import scala.math.ceil
import scala.annotation.tailrec

/**
 * Calculates the optimal value of a hand in blackjack.
 * Handles flexible Ace values (1 or 11) and WildAce values (5-11).
 * Returns the highest value <= 21, or lowest value if all bust.
 * 
 * @param hand List of cards to evaluate
 * @return Optimal hand value
 * 
 * Examples:
 * - [Ace, 10] -> 21 (Ace as 11)
 * - [Ace, Ace, 9] -> 21 (one Ace as 11, one as 1)
 * - [10, 10, 5] -> 25 (busted, returns minimum)
 */
def handValue(hand: Hand): Int =
    var fixedSum = 0 // Sum of non-flexible cards
    val flexOptions = scala.collection.mutable.ListBuffer[List[Int]]()

    // Categorize cards by type
    hand.foreach {
        case Cards(_, Values.Number(n), _) => 
          fixedSum += n
        case Cards(_, Values.Jack | Values.Queen | Values.King, _) => 
          fixedSum += 10
        case Cards(_, Values.Ace, CardType.Normal) => 
          flexOptions += List(1, 11) // Normal Ace: 1 or 11
        case Cards(_, Values.Ace, CardType.WildAce) => 
          flexOptions += List(5, 6, 7, 8, 9, 10, 11) // WildAce: any value 5-11
        case Cards(_, Values.Ace, CardType.Saboteur | CardType.Vanguard) => 
            // Saboteur/Vanguard Aces behave like normal Aces
            flexOptions += List(1, 11)
    
    }

    /**
     * Recursively generates all possible hand totals given flexible cards.
     * @param current Current sum including fixed cards
     * @param remaining Remaining flexible card options
     * @return List of all possible totals
     */
    def allTotals(current: Int, remaining: List[List[Int]]): List[Int] =
        remaining match
        case Nil => List(current)
        case options :: rest =>
            options.flatMap(v => allTotals(current + v, rest))

    val totals =
        allTotals(fixedSum, flexOptions.toList)

    // Return highest non-bust value, or lowest if all bust
    val nonBust = totals.filter(_ <= 21)
    if nonBust.nonEmpty then nonBust.max
    else totals.min

/**
 * Handles special Mayhem card effects when dealt to a player.
 * Currently only Saboteur cards trigger special logic (phase change).
 * 
 * @param state Current game state
 * @param player Player who received the card
 * @param card Card that was dealt
 * @return Tuple of (updated state, final card)
 */
def handleMayhemOnDeal(state: State, player: Player, card: Cards): (State, Cards) =
  card.typeCard match
    case CardType.Saboteur =>
      // Transition to SaboteurTargeting phase
      val queued = state.copy(
        phase = GamePhase.SaboteurTargeting,
        pendingSaboteur = Some(player.userId)
      )
      val resolved = advanceSaboteurPhase(queued)
      (resolved, card)

    case _ =>
      // No special handling for Normal, WildAce, or Vanguard on deal
      (state, card)

/**
 * Checks if a card is a special Mayhem card.
 * @param card Card to check
 * @return true if Saboteur, WildAce, or Vanguard; false if Normal
 */
def isMayhem(card: Cards): Boolean =
  card.typeCard match
    case CardType.Normal => false
    case _               => true

/**
 * Refreshes the deck if empty by generating a new one.
 * @param deck Current deck
 * @return Original deck if non-empty, otherwise new deck
 */
def refreshDeckIfEmpty(deck: Deck): Deck =
  if deck.isEmpty then generateDeck()
  else deck

/**
 * Prepares a deck for dealer to draw from.
 * Ensures deck is non-empty and contains at least one Normal card
 * (dealer cannot draw Mayhem cards).
 * @param deck Current deck
 * @return Prepared deck suitable for dealer
 */
def prepareDealerDeck(deck: Deck): Deck =
  val nonEmpty = refreshDeckIfEmpty(deck)
  // If deck only has Mayhem cards, generate fresh deck
  if nonEmpty.forall(isMayhem) then
    generateDeck()
  else
    nonEmpty

/**
 * Draws the next Normal (non-Mayhem) card for the dealer.
 * Skips over Mayhem cards, moving them to the back of the deck.
 * Dealer never receives special Mayhem cards.
 * 
 * @param deck Deck to draw from (must be non-empty)
 * @return Tuple of (card drawn, remaining deck)
 */
def nextDealerCard(deck: Deck): (Cards, Deck) =
  require(deck.nonEmpty, "Cannot draw from empty deck")
  @tailrec
  def loop(d: Deck): (Cards, Deck) =
    d match
      case Nil =>
        throw new IllegalStateException()

      case x :: xs =>
        if !isMayhem(x) then
          (x, xs)  // Found Normal card
        else
          loop(xs :+ x) // Skip Mayhem, move to back

  loop(deck)

/**
 * Executes the dealer's turn following standard blackjack rules:
 * - Dealer must hit on 16 or below
 * - Dealer must stand on 17 or above
 * - Dealer only draws Normal cards (no Mayhem)
 * 
 * @param state State after all players finished dealing
 * @return State with dealer's final hand and result
 */
def dealerPlay(state: State): State =
  @tailrec
  def loop(s: State): State =
    val dealer = s.dealer
    val currentScore = handValue(dealer.currentHand)
    val busted = currentScore > 21

    // Update dealer with current score and bust status
    val updatedDealer =
      dealer.copy(
        totalDealerHandScrore = currentScore,
        dealerIsBusted = busted
      )
    val baseState = s.copy(dealer = updatedDealer)

    // Stop if dealer busts or reaches 17+
    if busted || currentScore >= 17 then
      baseState
    else
      // Dealer must hit (score < 17)
      val preparedDeck = prepareDealerDeck(baseState.dealer.masterDeck)
      if preparedDeck.isEmpty then
        //Very defensive, but should never happen because prepareDealerDeck regenerates
        baseState
      else
        val (cardToDraw, restDeck) = nextDealerCard(preparedDeck)
        val newHand = baseState.dealer.currentHand :+ cardToDraw
        val newScore = handValue(newHand)

        val newDealer =
          baseState.dealer.copy(
            masterDeck = restDeck,
            currentHand = newHand,
            totalDealerHandScrore = newScore,
            dealerIsBusted = newScore > 21
          )

        // Continue dealer's turn with updated state
        loop(baseState.copy(dealer = newDealer))

  loop(state)


/**
 * Deals initial hands at the start of a round.
 * Deals 2 cards to dealer and each living player.
 * Dealer only receives Normal cards, players can receive Mayhem cards.
 * If any player receives a Saboteur in their initial hand, 
 * transitions to SaboteurTargeting phase before Dealing.
 * 
 * @param state State after all players have chosen targets
 * @return State with initial hands dealt and appropriate phase set
 */
private def initialDeal(state: State): State =
  require(state.dealingOrder.nonEmpty, "Need at least one player to deal")
  require(state.dealer.masterDeck.nonEmpty, "Deck cannot be empty at initial deal")
  val aliveOrder: Seq[Player] =
      state.dealingOrder.filter(isAlive)

  if aliveOrder.isEmpty then
      return state

  var s: State = state
  var deck: Deck = state.dealer.masterDeck

  /**
   * Draws any card from deck (players can get Mayhem cards).
   * Refreshes deck if empty.
   */
  def drawCard(): Cards =
      if deck.isEmpty then
      deck = generateDeck()
      val card = deck.head
      deck = deck.tail
      card

  /**
   * Draws a Normal (non-Mayhem) card for the dealer.
   * Finds first non-Mayhem card in deck and removes it.
   * Refreshes deck if no Normal cards available.
   */
  def drawDealerCard(): Cards =
    if deck.isEmpty then
        deck = generateDeck()
    
    // Find first non-Mayhem card
    val nonMayhemIndex = deck.indexWhere(!isMayhem(_))
    if nonMayhemIndex == -1 then
        // No non-Mayhem cards left, generate new deck
        deck = generateDeck()
        drawDealerCard()
    else
        val card = deck(nonMayhemIndex)
        // Remove the card and put any Mayhem cards we skipped at the end
        deck = deck.take(nonMayhemIndex) ++ deck.drop(nonMayhemIndex + 1)
        card

  // Deal 2 cards to dealer & all players
  for _ <- 1 to 2 do
      // Deal to dealer first
      val dealerCard = drawDealerCard()
      val newDealerHand = s.dealer.currentHand :+ dealerCard
      val newDealerScore = handValue(newDealerHand)

      s = s.copy(
      dealer = s.dealer.copy(
          currentHand            = newDealerHand,
          totalDealerHandScrore  = newDealerScore
      )
      )

      // Deal to each player
      aliveOrder.foreach { pOrder =>
      val playerCard = drawCard()

      s = updatePlayer(s, pOrder.userId) { pl =>
          val newHand  = pl.currentHand :+ playerCard
          val newScore = handValue(newHand)
          pl.copy(
          currentHand          = newHand,
          totalPlayerHandScore = newScore
          )
      }
      }

  // Update deck in state
  val finalDealer = s.dealer.copy(masterDeck = deck)
  s = s.copy(dealer = finalDealer)

  // Check for players with Saboteur cards in initial hand
  val playersWithSaboteurs = s.players.filter { p =>
      isAlive(p) && p.currentHand.exists(_.typeCard == CardType.Saboteur)
  }

  val firstAliveId = aliveOrder.head.userId
  val firstAliveCurrent = s.players.find(_.userId == firstAliveId).getOrElse(s.currentPlayer)

  // Handle Saboteur cards drawn during initial deal
  if playersWithSaboteurs.nonEmpty then
      val allSaboteurIds = playersWithSaboteurs.map(_.userId).toList
      val queuedState = s.copy(
        phase = GamePhase.SaboteurTargeting,
        pendingSaboteur = Some(allSaboteurIds.head),
        pendingSaboteurs = allSaboteurIds.tail,
        currentPlayer = firstAliveCurrent
      )
      advanceSaboteurPhase(queuedState)
  else
      // No saboteurs - proceed to normal Dealing phase
      s.copy(
      phase = GamePhase.Dealing,
      currentPlayer = firstAliveCurrent
      )
