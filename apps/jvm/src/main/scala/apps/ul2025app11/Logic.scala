package apps.ul2025app11

import cs214.webapp.*
import cs214.webapp.server.{StateMachine}
import cs214.webapp.IllegalMoveException
import ujson.Value

import scala.annotation.unused
import scala.util.{Random, Try, Success, Failure}
import scala.annotation.targetName
import scala.math.ceil

/**
 * Main game logic for Blackjack Mayhem.
 * Implements the state machine that handles all game phases, player actions,
 * card dealing, combat resolution, and win/loss conditions.
 */
class Logic extends StateMachine[Event, State, View]:


    override def wire: AppWire[Event, View] = Wire

    /** Pause duration (in milliseconds) between rounds for UI rendering */
    private val BETWEEN_ROUNDS_PAUSE_MS = 300

    override val appInfo: AppInfo = AppInfo(
        id = "ul2025app11",
        name = "Blackjack Mayhem",
        description = "Blackjack Mayhem: Battle royale blackjack with HP, special Mayhem cards, and strategic attacks. Bet your health, beat the dealer, damage opponents!",
        year = 2025
    )

    /**
     * Initializes a new game with the given players.
     * @param clients Player IDs (2-4 players required, all must be unique)
     * @return Initial game state with players at 20 HP each
     * @requires that the argument is not null
     * @ensures that the return statement is not null
     */
    override def init(clients: Seq[UserId]): State = 
        require(clients != null, "Clients cannot be null")
        val clientCondition = clients.length >= 2 && clients.length <= 4
        val clientsDistinctNames = clients.diff(clients.distinct).isEmpty
        require(clientCondition && clientsDistinctNames)

        val initialPhase = GamePhase.Start

        // Create player objects with starting values
        val players: List[Player] = clients.map(x => {
            Player(
                userId = x,
                targetPlayer = None,
                hp = 20, // Starting health points
                isReady = false,
                isStanding = false,
                betAmountHp = 0,  
                currentHand = List(),
                totalPlayerHandScore = 0,
                playerAction = None,
                hasVanguardShield = false,
                isSabotaged = false,
                tookDamage = false,
                lastRoundResult = None,
                rematchDecision = None
            )
        }).toList

        val masterDeck: Deck = generateDeck()
        val dealer = Dealer(
                            masterDeck,
                            currentHand = List(),
                            totalDealerHandScrore = 0,
                            dealerIsBusted = false
                            )
        val currentPlayer = players.head
        val dealingOrder = players.toSeq

        GameState(
            initialPhase,
            players,
            dealer,
            currentPlayer,
            dealingOrder,
            None,
            List(),
            1,
            None,
            Set()
            ).ensuring(_ != null, "State must not be null")

    /**
     * Main transition function that routes events to appropriate phase handlers.
     * @param state Current game state
     * @param userId Player performing the action
     * @param event Action being performed
     * @return Try[Seq[Action[State]]] - Success with actions to perform, or Failure with error
     * @requires that the arguments are not null and that the UserId is not empty
     * @ensures that the return statement is not null
     */
    override def transition(state: State)(
        userId: UserId,
        event: Event
    ): Try[Seq[Action[State]]] = 
        require(state != null, "State cannot be null")
        require(userId.nonEmpty && userId != null, "UserId cannot be null")
        require(event != null, "Event must not be null")
        state.phase match
            case GamePhase.Start =>
                startPhaseHandler(state, userId, event).ensuring(_ != null, "Returned state cannot be null")

            case GamePhase.Betting =>
                bettingPhaseHandler(state, userId, event).ensuring(_ != null, "Returned state cannot be null")

            case GamePhase.Targeting =>
                targetingPhaseHandler(state, userId, event).ensuring(_ != null, "Returned state cannot be null")

            case GamePhase.Dealing =>
                dealingPhaseHandler(state, userId, event).ensuring(_ != null, "Returned state cannot be null")

            case GamePhase.SaboteurTargeting =>
                saboteurPhaseHandler(state, userId, event).ensuring(_ != null, "Returned state cannot be null")

            case GamePhase.GameOver =>
                gameOverPhaseHandler(state, userId, event).ensuring(_ != null, "Returned state cannot be null")


     /**
     * Creates a view of the game state.
     * Hides sensitive information (e.g., opponent targets) and includes only
     * what the player should see at this moment.
     * @param state Current game state
     * @param userId Player requesting the view
     * @return View object containing visible game information
     */
    override def project(state: State)(userId: UserId): View = 
        require(state.players.exists(_.userId == userId), s"User $userId not in game")
        val me = state.players.find(_.userId == userId).get       
        val opponents = state.players
            .filter(_.userId != userId)
            .map(p => p.copy(targetPlayer = None))

        // Check if player needs to acknowledge round summary
        val canAckNextRound = state.roundSummary.nonEmpty 
                            && !state.roundSummaryAck.contains(userId) 
                            && isAlive(me)

        // Determine which actions are currently available to this player
        val possibleActions: Set[ActionTag] = 
            (state.phase, state.currentPlayer.userId == userId, isAlive(me)) match

            case (GamePhase.Start, _, _) =>
                Set(ActionTag.CanBet)

            case (GamePhase.Betting, true, true) if me.betAmountHp == 0 && !canAckNextRound =>
                Set(ActionTag.CanBet)

            case (GamePhase.Targeting, true, true) if me.targetPlayer.isEmpty =>
                Set(ActionTag.CanTarget)

            case (GamePhase.Dealing, true, true) if me.totalPlayerHandScore <= 21 && !me.isStanding =>
                val base = scala.collection.mutable.Set[ActionTag]()
                // Can only hit if not at 21
                if me.totalPlayerHandScore < 21 then 
                    base += ActionTag.CanHit
                // Sabotaged players must hit, cannot stand
                if !me.isSabotaged then 
                    base += ActionTag.CanStand
                base.toSet

            case (GamePhase.SaboteurTargeting, _, _) 
                if state.pendingSaboteur.contains(userId) =>
                Set(ActionTag.CanChooseSaboteurTarget)

            case (GamePhase.GameOver, _, _) if me.rematchDecision.isEmpty =>
                Set(ActionTag.CanDecideRematch)

            case _ =>
                Set.empty

        // Create view of round summary with acknowledgment status
        val summaryView = state.roundSummary.map { summary =>
            RoundSummaryView(
                roundNumber = summary.roundNumber,
                winners = summary.winners,
                eliminated = summary.eliminated,
                dealerHand = summary.dealerHand,
                dealerScore = summary.dealerScore,
                dealerBusted = summary.dealerBusted,
                acknowledged = state.roundSummaryAck.contains(userId)
            )
        }

        View(
            yourPlayerView = me,
            opponentView = opponents,
            dealerView = state.dealer,
            possibleActions = possibleActions,
            currentPhase = state.phase,
            isYourTurn = state.currentPlayer.userId == userId,
            roundNumber = state.roundNumber,
            roundSummary = summaryView
        ).ensuring(_ != null, "Returned view cannot be null")
    
    /**
     * Finds the next valid saboteur from a queue of pending saboteurs.
     * A saboteur is valid if there exists at least one living, non-standing target
     * they can sabotage, and the saboteur themselves is still alive.
     * @param state Current game state
     * @param saboteurs List of player IDs with saboteur cards
     * @return Option[UserId] - Next valid saboteur, or None if no valid saboteurs remain
     */
    private def findNextValidSaboteur(state: State, saboteurs: List[UserId]): Option[UserId] =
        require(saboteurs.forall(id => state.players.exists(_.userId == id)), 
            "All saboteurs must exist in players list")
        saboteurs.find { sabId =>
            state.players.exists { target =>
                target.userId != sabId &&
                isAlive(target) &&
                !target.playerAction.contains(PlayerAction.Stand) &&
                isAlive(state.players.find(_.userId == sabId).get)
            }
        }

    /**
     * Resolves a round after all players have finished dealing.
     * Steps: dealer plays, compute results, create round summary.
     * @param state State after all players finished dealing
     * @return State with round results and summary
     */
    private def resolveRoundAfterDealing(state: State): State =
        val afterDealer = dealerPlay(state)
        val withResults = computeRoundResults(afterDealer)
        val summary = RoundSummaryData(
            roundNumber = state.roundNumber,
            winners = withResults.players.collect {
                case p if p.lastRoundResult.contains(RoundResult.Win) => p.userId
            },
            eliminated = withResults.players.filterNot(isAlive).map(_.userId),
            dealerHand = withResults.dealer.currentHand,
            dealerScore = withResults.dealer.totalDealerHandScrore,
            dealerBusted = withResults.dealer.dealerIsBusted
        )
        withResults.copy(roundSummary = Some(summary) )

    /**
     * Post-render resolution after round summary is displayed.
     * Applies healing to winners, deals damage to losers, checks for game end,
     * and either transitions to GameOver or resets for next round.
     * @param state State with round summary present
     * @return State ready for next phase (GameOver or new round)
     */
    private def postRenderResolving(state: State): State =
        require(state.roundSummary.isDefined, "Cannot resolve without round summary")
        val healedPlayers = healWinners(state.players)
        val damagedPlayers = dealDamage(healedPlayers)
        val afterAttacking = state.copy(
            players = damagedPlayers,
            dealingOrder = damagedPlayers.filter(isAlive),
            pendingSaboteur = None,
            pendingSaboteurs = List()
        )
        val living = afterAttacking.players.filter(isAlive)

        // Check if game is over (0 or 1 player remaining)
        if living.size <= 1 then
            val resetReady = afterAttacking.players.map(_.copy(isReady = false, rematchDecision = None))
            afterAttacking.copy(
                phase = GamePhase.GameOver,
                players = resetReady,
                currentPlayer = living.headOption.getOrElse(afterAttacking.currentPlayer),
                roundSummary = None,
                roundSummaryAck = Set()
            )
        else
            val summary = afterAttacking.roundSummary
            resetForNextRound(afterAttacking, summary.get)


    /**
     * Deals a card to a player and updates the deck.
     * Refreshes the deck if it runs out of cards.
     * @param state Current game state
     * @param player Player receiving the card
     * @return Tuple of (updated state, card dealt)
     */
    private def dealCardToPlayer(state: State, player: Player): (State, Cards) =
        require(isAlive(player), "Cannot deal to dead player")
        val deck0 = refreshDeckIfEmpty(state.dealer.masterDeck)
        require(deck0.nonEmpty, "Deck is empty")
        
        val (card, newDeck) = drawValidCard(state, player, deck0, 0)
        val updatedState = state.copy(dealer = state.dealer.copy(masterDeck = newDeck))
        (updatedState, card)

    /**
     * Recursively draws a valid card from the deck.
     * Skips Saboteur cards if conditions aren't met:
     * - Another player already has the Saboteur
     * - Drawing it would bust the player
     * - No valid targets exist for sabotage
     * @param state Current game state
     * @param player Player drawing the card
     * @param deck Deck to draw from
     * @param depth Recursion depth (prevents infinite loops)
     * @return Tuple of (card drawn, remaining deck)
     */
    def drawValidCard(state: State, player: Player, deck: Deck, depth: Int): (Cards, Deck) =
        require(depth < 100, "Exceeded maximum recursion depth drawing cards")
        require(deck.nonEmpty, "Cannot draw from empty deck")        
        val card = deck.head
        val rest = deck.tail
        
        // Special handling for Saboteur card
        if card == Cards(Suit.Hearts, Values.Jack, CardType.Saboteur) then
            val someoneAlreadyHasSaboteur = state.players.exists(p => 
                p.currentHand.contains(Cards(Suit.Hearts, Values.Jack, CardType.Saboteur))
            )
            
            val wouldBustMe = 
                val testHand = player.currentHand :+ card
                handValue(testHand) > 21
            
            val noValidTargets = state.players.forall(p => 
                p.userId == player.userId ||
                p.isStanding || 
                handValue(p.currentHand) > 21 || 
                !isAlive(p)
            )
            
            val shouldSkip = someoneAlreadyHasSaboteur || wouldBustMe || noValidTargets

            if shouldSkip then
                // Put card at bottom of deck and try again
                val newDeck = 
                    if rest.nonEmpty then
                        rest ++ List(card)
                    else
                        generateDeck() ++ List(card)
                
                drawValidCard(state, player, newDeck, depth + 1)
            else
                (card, rest)
        else
            (card, rest)

    /**
     * Handles Start phase events.
     * Players ready up before transitioning to Betting phase.
     * @param state Current state (must be in Start phase)
     * @param userId Player performing action
     * @param event Event being processed
     * @return Try[Seq[Action[State]]] with render actions
     */
    private def startPhaseHandler(state: State, userId: UserId, event: Event): Try[Seq[Action[State]]] = 
        require(state.phase == GamePhase.Start, "Must be in starting phase")
        event match
            case Event.PlaceBet(false, _) => 
                val st1 = updatePlayer(state, userId)(_.copy(isReady = true))
                val everyoneReady = allPlayersReady(st1.players)
                val nextState =
                    if everyoneReady then
                        val firstAlive = st1.dealingOrder.find(isAlive).getOrElse(st1.currentPlayer)
                        st1.copy(
                            phase = GamePhase.Betting,
                            currentPlayer = firstAlive
                        )
                    else st1
                Success(Seq(Action.Render(nextState)))
                        
            case _ =>
                Failure(IllegalMoveException("Ready up before we start"))


    /**
     * Handles Betting phase events.
     * Players wager HP. Once all bets are placed, transition to Targeting.
     * Also handles acknowledgment of previous round summaries.
     * @param state Current state (must be in Betting phase)
     * @param userId Player performing action
     * @param event Event being processed
     * @return Try[Seq[Action[State]]] with render actions
     */
    private def bettingPhaseHandler(
        state: State,
        userId: UserId,
        event: Event): Try[Seq[Action[State]]] = 
        require(state.phase == GamePhase.Betting, "Must be in betting phase")
        event match
            case Event.AcknowledgeNextRound =>
                val st1 = state.copy(roundSummaryAck = state.roundSummaryAck + userId)
                val alive = st1.players.count(isAlive)
                val everyoneAcked = alive == 0 || st1.roundSummaryAck.size >= alive
                val cleared =
                    if everyoneAcked then
                        st1.copy(roundSummary = None, roundSummaryAck = Set())
                    else st1
                Success(Seq(
                    Action.Render(cleared)
                    ))

            case Event.PlaceBet(true, betAmount) => 
                val meOpt = state.players.find(_.userId == userId)
                meOpt match
                    case None => Failure(IllegalMoveException("Unknown player"))
                    case Some(me) => 
                        // Must acknowledge round summary before betting
                        if state.roundSummary.nonEmpty
                            && !state.roundSummaryAck.contains(userId)
                            && isAlive(me) then
                            return Failure(IllegalMoveException("Confirm next round before betting"))

                        if !isAlive(me) 
                            then return Failure(IllegalMoveException("Dead cant bet"))
                        if me.betAmountHp > 0 
                            then return Failure(IllegalMoveException("Bet already made"))

                        // Handle bet placement
                        val st1: State = 
                            if me.hp == 1 then
                                // Player at 1 HP automatically bets 1
                                updatePlayer(state, userId)(p => p.copy(betAmountHp = 1))
                            else 
                                val maxBet = me.hp - 1 // Must keep at least 1 HP
                                if betAmount <= 0 || betAmount > maxBet then 
                                    return Failure(IllegalMoveException("Invalid bet amount"))
                                
                                updatePlayer(state, userId) {
                                    p => p.copy(
                                        betAmountHp = betAmount,
                                        hp = p.hp - betAmount // Deduct bet from HP
                                    )
                                }
                        
                        val allDone = allBetsPlaced(st1.players)

                        val nextState =
                            if allDone then 
                                val firstAlive = st1.dealingOrder.find(isAlive).getOrElse(st1.currentPlayer)
                                st1.copy(
                                    phase = GamePhase.Targeting,
                                    currentPlayer = firstAlive
                                ) 
                            else st1.copy(currentPlayer = nextActivePlayer(st1))
                        
                        Success(Seq(Action.Render(nextState)))
            
            case _ => Failure(IllegalMoveException(s"${event} No more bets, guys."))
                                        

    /**
     * Handles Targeting phase events.
     * Players select opponents to attack. Once all targets chosen, deal initial hands.
     * @param state Current state (must be in Targeting phase)
     * @param userId Player performing action
     * @param event Event being processed
     * @return Try[Seq[Action[State]]] with render actions
     */
    private def targetingPhaseHandler(
        state: State, 
        userId: UserId, 
        event: Event): Try[Seq[Action[State]]] = 
        require(state.phase == GamePhase.Targeting, "Must be in targeting phase")
        event match
            case Event.Attack(opponent) =>
                if userId != state.currentPlayer.userId then 
                    return Failure(IllegalMoveException("Not Your Turn Dummy"))
                if !isAlive(opponent) then 
                    return Failure(IllegalMoveException("Hes already dead"))

                val st1 = updatePlayer(state, userId) {
                    p => p.copy(targetPlayer = Some(opponent.userId))
                }

                val allChosen = allTargetsChosen(st1.players)

                val nextState = 
                    if allChosen then initialDeal(st1) // Deal starting hands
                    else st1.copy(currentPlayer = nextActivePlayer(st1))
                
                Success(Seq(Action.Render(nextState)))
    
            case _ => Failure(IllegalMoveException("Seems like you forgot to target a player pardner"))

     /**
     * Handles Dealing phase events (Hit and Stand).
     * Players draw cards trying to get close to 21 without busting.
     * When all players are done, dealer plays and round resolves.
     * @param state Current state (must be in Dealing phase)
     * @param userId Player performing action
     * @param event Event being processed
     * @return Try[Seq[Action[State]]] with render/pause actions
     */
    private def dealingPhaseHandler(
        state: State, 
        userId: UserId, 
        event: Event): Try[Seq[Action[State]]] = 
        require(state.phase == GamePhase.Dealing, "Must be in dealing phase")
        event match
            case Event.Hit(true) =>
                if userId != state.currentPlayer.userId then 
                    return Failure(IllegalMoveException("Wait for ur turn"))

                val me = state.currentPlayer
                if !isAlive(me) || me.totalPlayerHandScore > 21 || me.isStanding then 
                    return Failure(IllegalMoveException("Cant hit"))

                // Deal card and handle special Mayhem card effects
                val (st0, drawnCard) = dealCardToPlayer(state = state, player = me)
                val (st1, finalCard) = handleMayhemOnDeal(state = st0, player = me, card = drawnCard)

                // Update player with new card
                val st2 = updatePlayer(st1, userId) {
                    p => 
                        val newHand = p.currentHand :+ finalCard
                        val newScore = handValue(newHand)
                        val isBusted = if newScore > 21 then Some(RoundResult.Bust) else None
                        p.copy(
                            currentHand = newHand,
                            totalPlayerHandScore = newScore,
                            playerAction = Some(PlayerAction.Hit),
                            isSabotaged = false, // Clear sabotage after drawing
                            lastRoundResult = isBusted
                        )
                }               

                // If Saboteur was drawn, pause in SaboteurTargeting phase
                if st2.phase == GamePhase.SaboteurTargeting then 
                    val st3 = updatePlayer(st2, userId) {
                        p => p.copy(isStanding = true, playerAction = Some(PlayerAction.Stand))
                    }
                    Success(Seq(Action.Render(st3)))
                else 
                    val done = everyoneDoneDealing(st2)

                    if done then
                        // All players finished - resolve round with pause for UI
                        val st4 = resolveRoundAfterDealing(st2)
                        val st5 = postRenderResolving(st4)
                        Success(Seq(Action.Render(st4), Action.Pause(3500), Action.Render(st5)))
                    else
                        val nextState =
                            if handValue(st2.currentPlayer.currentHand) > 21 then
                                // Busted players auto-stand
                                val st3 = updatePlayer(st2, userId) (p => p.copy(isStanding = true))
                                st3.copy(currentPlayer = nextActivePlayer(st3))
                            else
                                if st2.currentPlayer.isStanding 
                                    then st2.copy(currentPlayer = nextActivePlayer(st2)) else st2
                        Success(Seq(Action.Render(nextState)))
    
            case Event.Stand(true) =>
                if userId != state.currentPlayer.userId then 
                    return Failure(IllegalMoveException("Not your turn"))

                val me = state.currentPlayer
                if me.isSabotaged then 
                    return Failure(IllegalMoveException("Youre Sabotaged! No standing"))

                val st1 = updatePlayer(state, userId) {
                    p => p.copy(isStanding = true, playerAction = Some(PlayerAction.Stand))
                }

                val done = everyoneDoneDealing(st1)
                
                if done then
                    // All players finished - resolve round
                    val st4 = resolveRoundAfterDealing(st1)
                    val st5 = postRenderResolving(st4)
                    Success(Seq(Action.Render(st4), Action.Pause(3500), Action.Render(st5)))
                else
                    val nextState = st1.copy(currentPlayer = nextActivePlayer(st1))
                    Success(Seq(Action.Render(nextState)))
    
            case _ => Failure(IllegalMoveException("only hit or stand during dealing"))

    /**
     * Handles Saboteur targeting phase.
     * Players with Saboteur cards choose victims to force redrawing.
     * Multiple saboteurs are processed sequentially.
     * @param state Current state (must be in SaboteurTargeting phase)
     * @param userId Player performing action
     * @param event Event being processed
     * @return Try[Seq[Action[State]]] with render actions
     */
    private def saboteurPhaseHandler(
        state: State, 
        userId: UserId, 
        event: Event): Try[Seq[Action[State]]] = 
        require(state.phase == GamePhase.SaboteurTargeting, "Must be in saboteur targeting phase")
        event match
            case Event.SaboteurTargetChosen(targetId) =>
                state.pendingSaboteur match
                    case None => Failure(IllegalMoveException("No active saboteur"))

                    case Some(sourceId) =>
                        if userId != sourceId then 
                            return Failure(IllegalMoveException("Only the saboteur can choose targets"))

                        val sourceOpt = state.players.find(_.userId == sourceId)
                        val targetOpt = state.players.find(_.userId == targetId)

                        (sourceOpt, targetOpt) match
                            case (Some(source), Some(target))
                                if isAlive(target) 
                                    && !target.playerAction.contains(PlayerAction.Stand) 
                                    && isAlive(source) =>
                                    // Apply sabotage effect
                                    val updatedPlayers =
                                        state.players.map {
                                            case p if p.userId == source.userId => 
                                                p.copy(isStanding = true,
                                                        playerAction = Some(PlayerAction.Stand))

                                            case p if p.userId == target.userId => 
                                                p.copy(
                                                    isSabotaged = true, // Mark as sabotaged
                                                    isStanding = false, // Must continue playing
                                                    playerAction = p
                                                                   .playerAction
                                                                   .filterNot(_ == PlayerAction.Stand)
                                                )

                                            case p => p
                                        }

                                    val newCurrent = 
                                        if state.currentPlayer.userId == source.userId then
                                            state
                                            .currentPlayer
                                            .copy(isStanding = true, 
                                                  playerAction = Some(PlayerAction.Stand))
                                        else
                                            state.currentPlayer

                                    val baseState = state.copy(
                                        players = updatedPlayers,
                                        currentPlayer = newCurrent,
                                        pendingSaboteur = None
                                    )

                                    val remainingSaboteurs = baseState.pendingSaboteurs

                                    // Check if more saboteurs need to choose targets
                                    val nextSaboteur = findNextValidSaboteur(baseState, remainingSaboteurs)

                                    val finalState = nextSaboteur match
                                        case Some(sabId) =>
                                            val remaining = remainingSaboteurs.filterNot(_ == sabId)
                                            baseState.copy(
                                                phase = GamePhase.SaboteurTargeting,
                                                pendingSaboteur = Some(sabId),
                                                pendingSaboteurs = remaining
                                            )
                                        // No more saboteurs - return to Dealing
                                        case None =>
                                            baseState.copy(
                                                phase = GamePhase.Dealing,
                                                pendingSaboteur = None,
                                                pendingSaboteurs = List()
                                            )

                                    Success(Seq(Action.Render(finalState)))
    
                            case _ => Failure(IllegalMoveException("Invalid target"))

                

            case _ => Failure(IllegalMoveException("must choose target"))

    /**
     * Handles GameOver phase events.
     * Players vote on rematch. If 2+ players vote yes, restart with those players.
     * @param state Current state (must be in GameOver phase)
     * @param userId Player performing action
     * @param event Event being processed
     * @return Try[Seq[Action[State]]] with render actions (possibly new game state)
     */
    private def gameOverPhaseHandler(state: State, userId: UserId, event: Event): Try[Seq[Action[State]]]=
        require(state.phase == GamePhase.GameOver, "Must be in game over phase")
        event match
            case Event.GameOverDecision(rematch) =>
                val st1 = updatePlayer(state, userId)(_.copy(rematchDecision = Some(rematch)))
                val everyoneDecided = st1.players.forall(_.rematchDecision.isDefined)

                if everyoneDecided then
                    val continuing = st1.players.filter(_.rematchDecision.contains(true))
                    if continuing.sizeIs >= 2 then
                        // Send a list of players who voted to continue
                        val clientIds = continuing.map(_.userId)
                        Success(Seq(Action.Render(init(clientIds))))
                    else
                        // Not enough players for rematch
                        Success(Seq(Action.Render(st1)))
                else
                    Success(Seq(Action.Render(st1)))
            
            case _ => Failure(IllegalMoveException(s"${event} Game is over. Ready up for rematch."))

        