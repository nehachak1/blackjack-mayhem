package apps.ul2025app11

import cs214.webapp.*
import cs214.webapp.server.{StateMachine}
import ujson.Value

import scala.annotation.unused
import scala.util.{Random, Try, Success, Failure}
import scala.annotation.targetName
import scala.annotation.tailrec
import scala.math.ceil

/**
 * Checks if a player is still alive (HP > 0).
 * @param p Player to check
 * @return true if player has positive HP
 */
def isAlive(p: Player): Boolean =
    p.hp > 0

/**
 * Checks if all living players have placed their bets for the round.
 * @param players All players in the game
 * @return true if every alive player has betAmountHp > 0
 */
def allBetsPlaced(players: List[Player]): Boolean =
    players.filter(isAlive).forall(_.betAmountHp > 0)

/**
 * Checks if all living players have chosen attack targets.
 * @param players All players in the game
 * @return true if every alive player has selected a targetPlayer
 */
def allTargetsChosen(players: List[Player]): Boolean =
    players.filter(isAlive).forall(_.targetPlayer.nonEmpty) 

/**
 * Checks if all players are ready to start the game.
 * @param players All players in the game
 * @return true if every player has isReady = true
 */
def allPlayersReady(players: List[Player]): Boolean =
    players.forall(_.isReady)

/**
 * Updates a specific player in the game state.
 * Applies the transformation function to both the players list and currentPlayer
 * if they match the target ID.
 * 
 * @param state Current game state
 * @param id UserId of player to update
 * @param f Transformation function to apply to the player
 * @return Updated state with player modified
 */
def updatePlayer(state: State, id: UserId)(f: Player => Player): State = 
  require(state.players.exists(_.userId == id), s"Player $id not found in game state")
  val newPlayers = state.players.map { p =>
      if p.userId == id then f(p) else p
  }
  val newCurrent =
      if state.currentPlayer.userId == id then f(state.currentPlayer)
      else state.currentPlayer

  state.copy(players = newPlayers, currentPlayer = newCurrent)
      .ensuring(_.players.size == state.players.size, "Player count must not change")
      .ensuring(_.players.exists(_.userId == id), "Updated player must still exist")
            
/**
 * Determines the next player who should take their turn.
 * Cycles through dealingOrder starting after the current player,
 * finding the first player who is:
 * - Alive (HP > 0)
 * - Not standing
 * - Not busted (score <= 21)
 * 
 * @param state Current game state
 * @return Next active player, or current player if no others eligible
 */
def nextActivePlayer(state: State): Player =
  require(state.dealingOrder.nonEmpty, "Dealing order cannot be empty")
  require(state.players.exists(_.userId == state.currentPlayer.userId), 
          "Current player must exist in players list")
  val playerMap = state.players.map(p => p.userId -> p).toMap
  
  // Get current state of all players in dealing order
  val aliveInOrder = state.dealingOrder
    .map(p => playerMap(p.userId))  // Use current player state
    .filter(p => isAlive(p) && !p.isStanding && p.totalPlayerHandScore <= 21)
  
  if aliveInOrder.isEmpty then return state.currentPlayer
  
  // Find current player's position in the original dealing order
  val currentIdx = state.dealingOrder.indexWhere(_.userId == state.currentPlayer.userId)
  
  // Create a rotated sequence starting after current player
  val rotated = state.dealingOrder.drop(currentIdx + 1) ++ state.dealingOrder.take(currentIdx + 1)
  
  // Find first active player in this rotated sequence
  val nextPlayer = rotated
    .map(p => playerMap(p.userId))
    .find(p => isAlive(p) && !p.isStanding && p.totalPlayerHandScore <= 21)
  
  nextPlayer.getOrElse(aliveInOrder.head)

/**
 * Heals winning and pushing players.
 * Winners and pushers recover half their bet amount (rounded up) as HP.
 * 
 * @param players All players in the game
 * @return Players with HP increased for winners/pushers
 */
def healWinners(players: List[Player]): List[Player] =
  players.map{
      p =>
          if (p.lastRoundResult == Some(RoundResult.Win)) 
              || (p.lastRoundResult == Some(RoundResult.Push)) then
                val newHp = p.hp + ceil(((p.betAmountHp.toDouble)/2)).toInt
                val newTookDamage = newHp < p.hp
                p.copy(hp = newHp, tookDamage = newTookDamage)
          else p
  }

/**
 * Deals damage to players based on attacks from winners.
 * Each winner deals their betAmountHp as damage to their chosen target.
 * Multiple attacks on the same target are cumulative.
 * Vanguard shield blocks damage if target also won this round.
 * 
 * @param players All players in the game
 * @return Players with HP reduced based on incoming attacks
 */
def dealDamage(players: List[Player]): List[Player] =
  // Aggregate all damage by target
  val targetsAndDamage: Map[UserId, Int] =
      players.collect {
          case p if (p.targetPlayer != None) && (p.lastRoundResult == Some(RoundResult.Win)) =>
          (p.targetPlayer.getOrElse("burner": UserId), p.betAmountHp)
      }.groupMapReduce(_._1)(_._2)(_ + _)

  players.map(
      p =>
          targetsAndDamage.get(p.userId) match
              case None => p // No incoming damage
              case Some(v) =>
                  // Vanguard shield protects winners only
                  if !(p.hasVanguardShield 
                  && (p.lastRoundResult == Some(RoundResult.Win))) then
                      val newHp = 
                        if p.hp - v >= 0 then 
                          p.hp - v 
                        else 0 // HP cannot go negative
                      val newTookDamage = newHp < p.hp
                      p.copy(hp = newHp, tookDamage = newTookDamage)
                  else p // Vanguard blocked the damage
  )

/**
 * Checks if the dealing phase is complete.
 * All living players must be either busted or standing.
 * 
 * @param state Current game state
 * @return true if all living players are done dealing
 */
def everyoneDoneDealing(state: State): Boolean =
  state.players.filter(isAlive).forall { p =>
    val busted = p.totalPlayerHandScore > 21
    val stood  = p.isStanding
    busted || stood
  }

/**
 * Computes round results by comparing each player's hand to the dealer's.
 * Sets lastRoundResult for each player (Win/Lose/Push/Bust).
 * Activates Vanguard shields for winners who have Vanguard cards.
 * 
 * Win conditions:
 * - Player didn't bust AND (dealer busted OR player score > dealer score)
 * 
 * @param state State after dealer finished playing
 * @return State with round results computed for all players
 */
def computeRoundResults(state: State): State =
  val dealerScore = state.dealer.totalDealerHandScrore
  val dealerBust = state.dealer.dealerIsBusted || dealerScore > 21

  val updatedDealer =
    state.dealer.copy(
      totalDealerHandScrore = dealerScore,
      dealerIsBusted = dealerBust
    )

  val updatedPlayers =
    state.players.map { p =>
      // Dead players or players who didn't bet get no result
      if p.hp <= 0 || p.betAmountHp <= 0 then
        p.copy(
          lastRoundResult = None,
          hasVanguardShield = false
        )
      else
        val playerScore = p.totalPlayerHandScore

        // Determine round outcome
        val result: RoundResult =
          if playerScore > 21 then
            RoundResult.Bust
          else if dealerBust then
            RoundResult.Win
          else if playerScore > dealerScore then
            RoundResult.Win
          else if playerScore < dealerScore then
            RoundResult.Lose
          else
            RoundResult.Push

        // Check if player has Vanguard card
        val hasVanguardInHand =
          p.currentHand.exists(_.typeCard == CardType.Vanguard)

        // Vanguard shield activates only for winners with Vanguard
        val shieldThisRound =
          result == RoundResult.Win && hasVanguardInHand

        p.copy(
          lastRoundResult = Some(result),
          hasVanguardShield = shieldThisRound
        )
    }

  state.copy(
    dealer = updatedDealer,
    players = updatedPlayers
  )

/**
 * Resets game state for the next round after damage/healing is applied.
 * Clears:
 * - Player hands, bets, targets, actions
 * - Dealer hand
 * - Vanguard shields, sabotage status, damage flags
 * 
 * Preserves:
 * - Player HP (already updated by healing/damage)
 * - Deck (continues from current state)
 * 
 * Removes eliminated players (HP <= 0) from dealing order.
 * Increments round number.
 * Attaches round summary for display.
 * 
 * @param state State after damage/healing applied
 * @param summary Summary data for the completed round
 * @return State ready for next Betting phase
 */
def resetForNextRound(state: State, summary: RoundSummaryData): State =
  //Reset everything except player HP and deck
  val sameDeck = state.dealer.masterDeck
  val newDealer = state.dealer.copy(
    masterDeck            = sameDeck,
    currentHand           = List(),
    totalDealerHandScrore = 0,
    dealerIsBusted        = false
  )

  val resetPlayers =
    state.players.map { p =>
      p.copy(
        isStanding = false,
        betAmountHp = 0,
        currentHand = List(),
        totalPlayerHandScore = 0,
        playerAction = None,
        hasVanguardShield = false,
        isSabotaged = false,
        tookDamage = false,
        targetPlayer = None,
        lastRoundResult = None,
        rematchDecision = None
      )
    }

  //Kick players that have died  
  val newOrder = resetPlayers.filter(_.hp > 0)
  val newCurrent = newOrder.headOption.getOrElse(state.currentPlayer)

  state.copy(
    phase         = GamePhase.Betting,
    players       = resetPlayers,
    dealer        = newDealer,
    currentPlayer = newCurrent,
    dealingOrder  = newOrder,
    roundNumber = state.roundNumber + 1,
    roundSummary = Some(summary),
    roundSummaryAck = Set()
  )

/**
 * Finds eligible targets for a Saboteur card.
 * Valid targets are:
 * - Not the saboteur themselves
 * - Alive (HP > 0)
 * - Not standing
 * - Not already busted (score < 21)
 * 
 * @param state Current game state
 * @param saboteurId UserId of the player with Saboteur card
 * @return List of players who can be sabotaged
 */
def eligibleSaboteurTargets(state: State, saboteurId: UserId): List[Player] =
  state.players.filter { p =>
    p.userId != saboteurId &&
    isAlive(p) &&
    !p.isStanding &&
    p.totalPlayerHandScore < 21
  }

/**
 * Advances through the Saboteur targeting phase.
 * Processes the queue of players with Saboteur cards.
 * If a saboteur has no valid targets, they automatically stand.
 * When all saboteurs are processed, transitions back to Dealing phase.
 * 
 * @param state State when entering or during SaboteurTargeting phase
 * @return State with next saboteur pending or back to Dealing phase
 */
def advanceSaboteurPhase(state: State): State =
  val queue = state.pendingSaboteur.toList ++ state.pendingSaboteurs

  @tailrec
  def loop(current: State, remaining: List[UserId]): State =
    remaining match
      case id :: rest =>
        val targets = eligibleSaboteurTargets(current, id)
        if targets.nonEmpty then
          // This saboteur has valid targets - wait for their choice
          current.copy(
            phase = GamePhase.SaboteurTargeting,
            pendingSaboteur = Some(id),
            pendingSaboteurs = rest
          )
        else
          // No valid targets - auto-stand this saboteur and continue
          val stood = updatePlayer(current, id) { p =>
            p.copy(isStanding = true, playerAction = Some(PlayerAction.Stand))
          }
          loop(stood.copy(pendingSaboteur = None, pendingSaboteurs = rest), rest)
      case Nil =>
        // No more saboteurs - return to Dealing phase
        current.copy(
          phase = GamePhase.Dealing,
          pendingSaboteur = None,
          pendingSaboteurs = List()
        )

  if queue.isEmpty then
    // No saboteurs to process
    state.copy(
      phase = GamePhase.Dealing,
      pendingSaboteur = None,
      pendingSaboteurs = List()
    )
  else
    loop(state, queue)

/**
 * Finds a player by their UserId.
 * Recursive implementation for finding player in list.
 * 
 * @param userId UserId to search for
 * @param players List of players to search
 * @return Some(Player) if found, None otherwise
 */
def playerFromUserId(userId: UserId, players: List[Player]): Option[Player] =
  players match
    case Nil => None
    case x :: xs => if x.userId == userId then Some(x) else playerFromUserId(userId, xs)
      
