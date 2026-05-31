package apps.ul2025app11

import cs214.webapp.*
import cs214.webapp.Action
import cs214.webapp.utils.WebappSuite
import scala.util.{Success, Failure}
import Wire.*

import munit.FunSuite
import scala.util.{Try, Success, Failure}

class Tests extends WebappSuite[Event, State, View]:
  val sm = Logic()

  // Helper to get a player from state
  def getPlayer(state: State, uid: UserId): Player =
    state.players.find(_.userId == uid).get

  // Helper to create a test opponent Player for Event.Attack
  def createTestOpponent(uid: UserId): Player =
    Player(
      userId = uid,
      targetPlayer = None,
      hp = 20,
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

  // Helper to place all bets
  def placeAllBets(state: State, userIds: Seq[UserId], betAmount: Int = 5): State =
    var s = state
    for uid <- userIds do
      s = assertSingleRender:
        sm.transition(s)(uid, Event.PlaceBet(true, betAmount))
    s

  // Helper to choose all targets (each targets the next player in list)
  def chooseAllTargets(state: State, userIds: Seq[UserId]): State =
    var s = state
    for (uid, idx) <- userIds.zipWithIndex do
      val targetIdx = (idx + 1) % userIds.length
      val targetPlayer = getPlayer(s, userIds(targetIdx))
      s = assertSingleRender:
        sm.transition(s)(uid, Event.Attack(targetPlayer))
    s

  def readyAllPlayers(state: State, userIds: Seq[UserId]): State =
    var s = state
    for uid <- userIds do
      s = assertSingleRender:
        sm.transition(s)(uid, Event.PlaceBet(false, 0))
    s

  def decideRematch(state: State, userIds: Seq[UserId], choice: Boolean): State =
    var s = state
    for uid <- userIds do
      s = assertSingleRender:
        sm.transition(s)(uid, Event.GameOverDecision(choice))
    s

  def acknowledgeRound(state: State, userIds: Seq[UserId]): State =
    var s = state
    for uid <- userIds do
      s = assertSingleRender:
        sm.transition(s)(uid, Event.AcknowledgeNextRound)
    s

/// # Unit tests

/// ## Initial state

  lazy val initState = sm.init(USER_IDS)
  lazy val readyState = readyAllPlayers(initState, USER_IDS)

  test("BJM: Initial state has all players at 20 HP (2pts)"):
    for uid <- USER_IDS do
      val player = getPlayer(initState, uid)
      assertEquals(player.hp, 20)

  test("BJM: Initial state has phase Start (1pt)"):
    assertEquals(initState.phase, GamePhase.Start)

  test("BJM: Initial state has empty hands (2pts)"):
    for uid <- USER_IDS do
      val player = getPlayer(initState, uid)
      assert(player.currentHand.isEmpty)
    assert(initState.dealer.currentHand.isEmpty)

  test("BJM: Initial state has deck generated (1pt)"):
    assert(initState.dealer.masterDeck.nonEmpty)
    assertEquals(initState.dealer.masterDeck.length, 52)

/// ## Start phase

  test("BJM: Start phase transitions to Betting only after everyone readies up (2pts)"):
    val afterOneReady = assertSingleRender:
      sm.transition(initState)(UID0, Event.PlaceBet(false, 0))
    assertEquals(afterOneReady.phase, GamePhase.Start)
    val readyPlayers = readyAllPlayers(afterOneReady, USER_IDS.tail)
    assertEquals(readyPlayers.phase, GamePhase.Betting)
    assert(readyPlayers.players.forall(_.isReady))

/// ## Betting phase

  lazy val bettingState = readyState

  test("BJM: Betting phase allows valid bet (3pts)"):
    val newState = assertSingleRender:
      sm.transition(bettingState)(UID0, Event.PlaceBet(true, 10))
    val player = getPlayer(newState, UID0)
    assertEquals(player.betAmountHp, 10)
    assertEquals(player.hp, 10) // 20 - 10

  test("BJM: Betting phase enforces max bet of HP-1 (3pts)"):
    assertFailure[IllegalMoveException]:
      sm.transition(bettingState)(UID0, Event.PlaceBet(true, 20))
    
    // Max bet should be 19
    val validState = assertSingleRender:
      sm.transition(bettingState)(UID0, Event.PlaceBet(true, 19))
    val player = getPlayer(validState, UID0)
    assertEquals(player.betAmountHp, 19)

  test("BJM: Betting phase forbids betting twice (2pts)"):
    val stateWithBet = assertSingleRender:
      sm.transition(bettingState)(UID0, Event.PlaceBet(true, 10))
    assertFailure[IllegalMoveException]:
      sm.transition(stateWithBet)(UID0, Event.PlaceBet(true, 5))

  test("BJM: Betting phase forbids invalid bet amounts (2pts)"):
    assertFailure[IllegalMoveException]:
      sm.transition(bettingState)(UID0, Event.PlaceBet(true, 0))
    assertFailure[IllegalMoveException]:
      sm.transition(bettingState)(UID0, Event.PlaceBet(true, -5))

  test("BJM: Betting phase transitions to Targeting when all bets placed (3pts)"):
    val allBetsState = placeAllBets(bettingState, USER_IDS, 5)
    assertEquals(allBetsState.phase, GamePhase.Targeting)

  test("BJM: 1 HP player can only bet 1 HP and HP not deducted (4pts)"):
    // Create a state with a 1 HP player
    val oneHpPlayer = getPlayer(bettingState, UID0).copy(hp = 1)
    val modifiedState = bettingState.copy(
      players = bettingState.players.map(p => if p.userId == UID0 then oneHpPlayer else p),
      currentPlayer = oneHpPlayer
    )
    
    val newState = assertSingleRender:
      sm.transition(modifiedState)(UID0, Event.PlaceBet(true, 1))
    val player = getPlayer(newState, UID0)
    assertEquals(player.betAmountHp, 1)
    assertEquals(player.hp, 1) // HP not deducted for 1 HP player

/// ## Targeting phase

  lazy val targetingState = placeAllBets(bettingState, USER_IDS, 5)

  test("BJM: Targeting phase allows choosing opponent (3pts)"):
    val targetPlayer = getPlayer(targetingState, UID1)
    val newState = assertSingleRender:
      sm.transition(targetingState)(UID0, Event.Attack(targetPlayer))
    val player = getPlayer(newState, UID0)
    assertEquals(player.targetPlayer, Some(targetPlayer.userId))


/// ## Initial deal

  test("BJM: Initial deal gives 2 cards to dealer and each player (4pts)"):
    val allTargetsState = chooseAllTargets(targetingState, USER_IDS)
    assertEquals(allTargetsState.dealer.currentHand.length, 2)
    for uid <- USER_IDS do
      val player = getPlayer(allTargetsState, uid)
      assertEquals(player.currentHand.length, 2)

  test("BJM: Initial deal calculates hand scores (3pts)"):
    val allTargetsState = chooseAllTargets(targetingState, USER_IDS)
    for uid <- USER_IDS do
      val player = getPlayer(allTargetsState, uid)
      assert(player.totalPlayerHandScore > 0)
    assert(allTargetsState.dealer.totalDealerHandScrore > 0)

/// ## Hand value calculations

  test("BJM: handValue calculates numbered cards correctly (2pts)"):
    val hand = List(
      Cards(Suit.Hearts, Values.Number(5), CardType.Normal),
      Cards(Suit.Diamonds, Values.Number(7), CardType.Normal)
    )
    assertEquals(handValue(hand), 12)

  test("BJM: handValue calculates face cards as 10 (2pts)"):
    val hand = List(
      Cards(Suit.Hearts, Values.King, CardType.Normal),
      Cards(Suit.Diamonds, Values.Queen, CardType.Normal)
    )
    assertEquals(handValue(hand), 20)

  test("BJM: handValue handles normal Ace optimally (3pts)"):
    val hand1 = List(
      Cards(Suit.Hearts, Values.Ace, CardType.Normal),
      Cards(Suit.Diamonds, Values.Number(9), CardType.Normal)
    )
    assertEquals(handValue(hand1), 20) // 11 + 9
    
    val hand2 = List(
      Cards(Suit.Hearts, Values.Ace, CardType.Normal),
      Cards(Suit.Diamonds, Values.King, CardType.Normal),
      Cards(Suit.Clubs, Values.Number(5), CardType.Normal)
    )
    assertEquals(handValue(hand2), 16) // 1 + 10 + 5 (Ace counts as 1)

  test("BJM: handValue handles WildAce optimally (3pts)"):
    val hand = List(
      Cards(Suit.Hearts, Values.Ace, CardType.WildAce),
      Cards(Suit.Diamonds, Values.Number(10), CardType.Normal)
    )
    val value = handValue(hand)
    assertEquals(value, 21) // WildAce should choose 11

  test("BJM: handValue returns minimum when all bust (2pts)"):
    val hand = List(
      Cards(Suit.Hearts, Values.King, CardType.Normal),
      Cards(Suit.Diamonds, Values.King, CardType.Normal),
      Cards(Suit.Clubs, Values.Number(5), CardType.Normal)
    )
    assertEquals(handValue(hand), 25)

/// ## Dealing phase - Hit

  test("BJM: Dealing phase allows player to hit (3pts)"):
    val dealingState = chooseAllTargets(targetingState, USER_IDS)
    // Skip if in SaboteurTargeting
    if dealingState.phase == GamePhase.Dealing then
      val currentPlayerId = dealingState.currentPlayer.userId
      val playerBeforeHit = getPlayer(dealingState, currentPlayerId)
      val initialHandSize = playerBeforeHit.currentHand.length
      
      val newState = assertSingleRender:
        sm.transition(dealingState)(currentPlayerId, Event.Hit(true))
      
      val player = getPlayer(newState, currentPlayerId)
      assertEquals(player.currentHand.length, initialHandSize + 1)

  test("BJM: Dealing phase forbids hitting when not your turn (2pts)"):
    val dealingState = chooseAllTargets(targetingState, USER_IDS)
    if dealingState.phase == GamePhase.Dealing then
      val wrongPlayer = USER_IDS.find(_ != dealingState.currentPlayer.userId).get
      assertFailure[IllegalMoveException]:
        sm.transition(dealingState)(wrongPlayer, Event.Hit(true))

/// ## Dealing phase - Stand

  test("BJM: Dealing phase allows player to stand (3pts)"):
    val dealingState = chooseAllTargets(targetingState, USER_IDS)
    if dealingState.phase == GamePhase.Dealing then
      val currentPlayerId = dealingState.currentPlayer.userId
      
      val newState = assertSingleRender:
        sm.transition(dealingState)(currentPlayerId, Event.Stand(true))
      
      val player = getPlayer(newState, currentPlayerId)
      assertEquals(player.playerAction, Some(PlayerAction.Stand))

  test("BJM: Dealing phase forbids standing when not your turn (2pts)"):
    val dealingState = chooseAllTargets(targetingState, USER_IDS)
    if dealingState.phase == GamePhase.Dealing then
      val wrongPlayer = USER_IDS.find(_ != dealingState.currentPlayer.userId).get
      assertFailure[IllegalMoveException]:
        sm.transition(dealingState)(wrongPlayer, Event.Stand(true))

/// ## Saboteur mechanics

  test("BJM: Saboteur forces player to stand and target to be sabotaged (4pts)"):
    // This test is probabilistic since Saboteurs are random
    // We'll create a state manually with a Saboteur
    val saboteurCard = Cards(Suit.Hearts, Values.Jack, CardType.Saboteur)
    val playerWithSaboteur = getPlayer(targetingState, UID0).copy(
      currentHand = List(saboteurCard, Cards(Suit.Diamonds, Values.Number(5), CardType.Normal))
    )
    val validTarget = getPlayer(targetingState, UID1).copy(
      isStanding = false,  // Changed: target is NOT standing
      playerAction = None  // Changed: no action taken yet
    )
    val stateWithSaboteur = targetingState.copy(
      phase = GamePhase.SaboteurTargeting,
      pendingSaboteur = Some(UID0),
      players = targetingState.players.map {
        case p if p.userId == UID0 => playerWithSaboteur
        case p if p.userId == UID1 => validTarget
        case p => p
      }
    )
    
    val newState = assertSingleRender:
      sm.transition(stateWithSaboteur)(UID0, Event.SaboteurTargetChosen(UID1))
    
    val saboteur = getPlayer(newState, UID0)
    val target = getPlayer(newState, UID1)
    assertEquals(saboteur.playerAction, Some(PlayerAction.Stand))
    assertEquals(target.isSabotaged, true)
    assertEquals(target.isStanding, false)
    assertEquals(target.playerAction, None)

  test("BJM: Sabotaged player cannot stand (2pts)"):
    val sabotagedPlayer = getPlayer(targetingState, UID0).copy(isSabotaged = true)
    val dealingState = targetingState.copy(
      phase = GamePhase.Dealing,
      currentPlayer = sabotagedPlayer,
      players = targetingState.players.map(p => if p.userId == UID0 then sabotagedPlayer else p)
    )
    
    assertFailure[IllegalMoveException]:
      sm.transition(dealingState)(UID0, Event.Stand(true))

/// ## Round results

  test("BJM: Player busting results in Bust (2pts)"):
    val bustedPlayer = getPlayer(targetingState, UID0).copy(
      totalPlayerHandScore = 22,
      betAmountHp = 5
    )
    val dealer = targetingState.dealer.copy(
      totalDealerHandScrore = 18,
      dealerIsBusted = false
    )
    val stateForResults = targetingState.copy(
      players = targetingState.players.map(p => if p.userId == UID0 then bustedPlayer else p),
      dealer = dealer
    )
    
    val resultState = computeRoundResults(stateForResults)
    val player = getPlayer(resultState, UID0)
    assertEquals(player.lastRoundResult, Some(RoundResult.Bust))

  test("BJM: Player beating dealer results in Win (2pts)"):
    val winningPlayer = getPlayer(targetingState, UID0).copy(
      totalPlayerHandScore = 20,
      betAmountHp = 5
    )
    val dealer = targetingState.dealer.copy(
      totalDealerHandScrore = 18,
      dealerIsBusted = false
    )
    val stateForResults = targetingState.copy(
      players = targetingState.players.map(p => if p.userId == UID0 then winningPlayer else p),
      dealer = dealer
    )
    
    val resultState = computeRoundResults(stateForResults)
    val player = getPlayer(resultState, UID0)
    assertEquals(player.lastRoundResult, Some(RoundResult.Win))

  test("BJM: Dealer bust means all non-busted players win (3pts)"):
    val player1 = getPlayer(targetingState, UID0).copy(
      totalPlayerHandScore = 18,
      betAmountHp = 5
    )
    val dealer = targetingState.dealer.copy(
      totalDealerHandScrore = 22,
      dealerIsBusted = true
    )
    val stateForResults = targetingState.copy(
      players = targetingState.players.map(p => if p.userId == UID0 then player1 else p),
      dealer = dealer
    )
    
    val resultState = computeRoundResults(stateForResults)
    val player = getPlayer(resultState, UID0)
    assertEquals(player.lastRoundResult, Some(RoundResult.Win))

  test("BJM: Equal scores result in Push (2pts)"):
    val player1 = getPlayer(targetingState, UID0).copy(
      totalPlayerHandScore = 18,
      betAmountHp = 5
    )
    val dealer = targetingState.dealer.copy(
      totalDealerHandScrore = 18,
      dealerIsBusted = false
    )
    val stateForResults = targetingState.copy(
      players = targetingState.players.map(p => if p.userId == UID0 then player1 else p),
      dealer = dealer
    )
    
    val resultState = computeRoundResults(stateForResults)
    val player = getPlayer(resultState, UID0)
    assertEquals(player.lastRoundResult, Some(RoundResult.Push))

/// ## Vanguard mechanics

  test("BJM: Vanguard gives shield on win (3pts)"):
    val vanguardCard = Cards(Suit.Diamonds, Values.Number(10), CardType.Vanguard)
    val winningPlayer = getPlayer(targetingState, UID0).copy(
      totalPlayerHandScore = 20,
      betAmountHp = 5,
      currentHand = List(vanguardCard, Cards(Suit.Hearts, Values.Number(10), CardType.Normal))
    )
    val dealer = targetingState.dealer.copy(
      totalDealerHandScrore = 18,
      dealerIsBusted = false
    )
    val stateForResults = targetingState.copy(
      players = targetingState.players.map(p => if p.userId == UID0 then winningPlayer else p),
      dealer = dealer
    )
    
    val resultState = computeRoundResults(stateForResults)
    val player = getPlayer(resultState, UID0)
    assertEquals(player.hasVanguardShield, true)

/// ## Healing and damage

  test("BJM: Winners heal for ceiling(bet/2) (3pts)"):
    val players = List(
      getPlayer(targetingState, UID0).copy(
        hp = 10,
        betAmountHp = 5,
        lastRoundResult = Some(RoundResult.Win)
      )
    )
    val healed = healWinners(players)
    assertEquals(healed.head.hp, 13) // 10 + ceil(5/2) = 10 + 3

  test("BJM: Push returns half of bet (2pts)"):
    val players = List(
      getPlayer(targetingState, UID0).copy(
        hp = 10,
        betAmountHp = 6,
        lastRoundResult = Some(RoundResult.Push)
      )
    )
    val healed = healWinners(players)
    assertEquals(healed.head.hp, 13) // 10 + ceil(6/2) = 10 + 3

  test("BJM: Winners deal bet amount as damage to target (3pts)"):
    val target = getPlayer(targetingState, UID1).copy(hp = 20)
    val attacker = getPlayer(targetingState, UID0).copy(
      betAmountHp = 5,
      targetPlayer = Some(target.userId),
      lastRoundResult = Some(RoundResult.Win)
    )
    val players = List(attacker, target)
    val damaged = dealDamage(players)
    assertEquals(damaged(1).hp, 15) // 20 - 5


  test("BJM: Vanguard shield blocks damage on win (3pts)"):
    val target = getPlayer(targetingState, UID1).copy(
      hp = 20,
      hasVanguardShield = true,
      lastRoundResult = Some(RoundResult.Win)
    )
    val attacker = getPlayer(targetingState, UID0).copy(
      betAmountHp = 5,
      targetPlayer = Some(target.userId),
      lastRoundResult = Some(RoundResult.Win)
    )
    val players = List(attacker, target)
    val damaged = dealDamage(players)
    assertEquals(damaged(1).hp, 20) // No damage due to shield


/// ## Deck management

  test("BJM: Deck regenerates when empty (2pts)"):
    val emptyDeck: Deck = List()
    val regenerated = refreshDeckIfEmpty(emptyDeck)
    assert(regenerated.nonEmpty)
    assertEquals(regenerated.length, 52)

  test("BJM: Dealer only draws non-Mayhem cards (3pts)"):
    val allMayhemDeck = List(
      Cards(Suit.Hearts, Values.Jack, CardType.Saboteur),
      Cards(Suit.Diamonds, Values.Number(10), CardType.Vanguard),
      Cards(Suit.Spades, Values.Ace, CardType.WildAce)
    )
    val prepared = prepareDealerDeck(allMayhemDeck)
    // Should regenerate when all Mayhem
    assertEquals(prepared.length, 52)

/// ## Game flow

  test("BJM: Game cycles through all phases (5pts)"):
    val s1 = readyAllPlayers(initState, USER_IDS)
    assertEquals(s1.phase, GamePhase.Betting)
    
    val s2 = placeAllBets(s1, USER_IDS, 5)
    assertEquals(s2.phase, GamePhase.Targeting)
    
    val s3 = chooseAllTargets(s2, USER_IDS)
    assert(s3.phase == GamePhase.Dealing || s3.phase == GamePhase.SaboteurTargeting)

  test("BJM: resetForNextRound clears state properly (3pts)"):
    val playerWithStuff = getPlayer(targetingState, UID0).copy(
      betAmountHp = 5,
      currentHand = List(Cards(Suit.Hearts, Values.King, CardType.Normal)),
      totalPlayerHandScore = 10,
      playerAction = Some(PlayerAction.Stand),
      hasVanguardShield = true,
      isSabotaged = true,
      targetPlayer = Some(UID1),
      lastRoundResult = Some(RoundResult.Win)
    )
    val stateToReset = targetingState.copy(
      players = targetingState.players.map(p => if p.userId == UID0 then playerWithStuff else p)
    )
    
    val summary = RoundSummaryData(
      stateToReset.roundNumber,
      List(),
      List(),
      stateToReset.dealer.currentHand,
      stateToReset.dealer.totalDealerHandScrore,
      stateToReset.dealer.dealerIsBusted
    )
    val reset = resetForNextRound(stateToReset, summary)
    val player = getPlayer(reset, UID0)
    
    assertEquals(player.betAmountHp, 0)
    assert(player.currentHand.isEmpty)
    assertEquals(player.totalPlayerHandScore, 0)
    assertEquals(player.playerAction, None)
    assertEquals(player.hasVanguardShield, false)
    assertEquals(player.isSabotaged, false)
    assertEquals(player.targetPlayer, None)
    assertEquals(player.lastRoundResult, None)

/// ## Project method tests

  test("BJM: project() hides opponent target selections (2pts)"):
    val targetingState = placeAllBets(bettingState, USER_IDS, 5)
    val targetPlayer = getPlayer(targetingState, UID1)
    val stateWithTarget = assertSingleRender:
      sm.transition(targetingState)(UID0, Event.Attack(targetPlayer))
    
    // UID0 has chosen target, view from UID1 should not see it
    val viewFromUID1 = sm.project(stateWithTarget)(UID1)
    val uid0AsOpponent = viewFromUID1.opponentView.find(_.userId == UID0).get
    assertEquals(uid0AsOpponent.targetPlayer, None)

  test("BJM: project() shows your own target selection (2pts)"):
    val targetingState = placeAllBets(bettingState, USER_IDS, 5)
    val targetPlayer = getPlayer(targetingState, UID1)
    val stateWithTarget = assertSingleRender:
      sm.transition(targetingState)(UID0, Event.Attack(targetPlayer))
    
    // UID0's own view should see their target
    val viewFromUID0 = sm.project(stateWithTarget)(UID0)
    assertEquals(viewFromUID0.yourPlayerView.targetPlayer, Some(targetPlayer.userId))


  test("BJM: project() returns empty actions when not your turn in Betting (2pts)"):
    val view = sm.project(bettingState)(UID1) // UID0's turn
    assert(view.possibleActions.isEmpty)

  test("BJM: project() returns PlaceBet action on your turn in Betting (3pts)"):
    val view = sm.project(bettingState)(UID0) // UID0's turn
    assert(view.possibleActions.contains(ActionTag.CanBet))

  test("BJM: project() returns correct max bet for 1 HP player (2pts)"):
    val oneHpPlayer = getPlayer(bettingState, UID0).copy(hp = 1)
    val modifiedState = bettingState.copy(
      players = bettingState.players.map(p => if p.userId == UID0 then oneHpPlayer else p),
      currentPlayer = oneHpPlayer
    )
    
    val view = sm.project(modifiedState)(UID0)
    assert(view.possibleActions.contains(ActionTag.CanBet))

  test("BJM: project() returns empty actions after betting (1pt)"):
    val stateAfterBet = assertSingleRender:
      sm.transition(bettingState)(UID0, Event.PlaceBet(true, 10))
    
    val view = sm.project(stateAfterBet)(UID0)
    assert(view.possibleActions.isEmpty) // Already bet

  test("BJM: project() returns Attack actions in Targeting phase (3pts)"):
    val targetingState = placeAllBets(bettingState, USER_IDS, 5)
    val view = sm.project(targetingState)(UID0)
    
    assert(view.possibleActions.contains(ActionTag.CanTarget))

  test("BJM: project() only shows alive opponents as targets (2pts)"):
    val targetingState = placeAllBets(bettingState, USER_IDS, 5)
    val deadPlayer = getPlayer(targetingState, UID1).copy(hp = 0)
    val stateWithDead = targetingState.copy(
      players = targetingState.players.map(p => if p.userId == UID1 then deadPlayer else p)
    )
    
    val view = sm.project(stateWithDead)(UID0)
    val aliveOpponents = view.opponentView.filter(_.hp > 0)
    assert(!aliveOpponents.exists(_.userId == UID1)) // Dead player not considered alive

  test("BJM: project() returns Hit and Stand in Dealing phase (3pts)"):
    val dealingState = chooseAllTargets(targetingState, USER_IDS)
    if dealingState.phase == GamePhase.Dealing then
      val currentPlayerId = dealingState.currentPlayer.userId
      val view = sm.project(dealingState)(currentPlayerId)
      
      val hasHit = view.possibleActions.contains(ActionTag.CanHit)
      val hasStand = view.possibleActions.contains(ActionTag.CanStand)
      assert(hasHit || hasStand) // Should have at least one action

  test("BJM: project() does not return Stand for sabotaged player (2pts)"):
    val dealingState = chooseAllTargets(targetingState, USER_IDS)
    if dealingState.phase == GamePhase.Dealing then
      val currentPlayerId = dealingState.currentPlayer.userId
      val sabotagedPlayer = dealingState.currentPlayer.copy(isSabotaged = true)
      val modifiedState = dealingState.copy(
        currentPlayer = sabotagedPlayer,
        players = dealingState.players.map(p => if p.userId == currentPlayerId then sabotagedPlayer else p)
      )
      
      val view = sm.project(modifiedState)(currentPlayerId)
      val hasStand = view.possibleActions.contains(ActionTag.CanStand)
      assert(!hasStand) // Sabotaged player cannot stand

  test("BJM: project() does not return Hit when at 21 (2pts)"):
    val dealingState = chooseAllTargets(targetingState, USER_IDS)
    if dealingState.phase == GamePhase.Dealing then
      val currentPlayerId = dealingState.currentPlayer.userId
      val playerAt21 = dealingState.currentPlayer.copy(totalPlayerHandScore = 21)
      val modifiedState = dealingState.copy(
        currentPlayer = playerAt21,
        players = dealingState.players.map(p => if p.userId == currentPlayerId then playerAt21 else p)
      )
      
      val view = sm.project(modifiedState)(currentPlayerId)
      val hasHit = view.possibleActions.contains(ActionTag.CanHit)
      assert(!hasHit) // Cannot hit at 21

  test("BJM: project() returns SaboteurTargetChosen for pending saboteur (3pts)"):
    val saboteurState = targetingState.copy(
      phase = GamePhase.SaboteurTargeting,
      pendingSaboteur = Some(UID0)
    )
    
    val view = sm.project(saboteurState)(UID0)
    assert(view.possibleActions.contains(ActionTag.CanChooseSaboteurTarget))

  test("BJM: project() does not return actions for non-saboteur in SaboteurTargeting (2pts)"):
    val saboteurState = targetingState.copy(
      phase = GamePhase.SaboteurTargeting,
      pendingSaboteur = Some(UID0)
    )
    
    val view = sm.project(saboteurState)(UID1) // Not the saboteur
    assert(view.possibleActions.isEmpty)

  test("BJM: project() exposes rematch action in GameOver phase (2pts)"):
    val gameOverState = targetingState.copy(
      phase = GamePhase.GameOver,
      players = targetingState.players.map(_.copy(isReady = false, rematchDecision = None))
    )
    val view = sm.project(gameOverState)(UID0)
    assert(view.possibleActions.contains(ActionTag.CanDecideRematch))

  test("BJM: GameOver restart waits for everyone to ready up (3pts)"):
    val basePlayers = targetingState.players.map(_.copy(isReady = false, rematchDecision = None))
    val gameOverState = targetingState.copy(
      phase = GamePhase.GameOver,
      players = basePlayers
    )
    val afterFirstReady = assertSingleRender:
      sm.transition(gameOverState)(UID0, Event.GameOverDecision(true))
    assertEquals(afterFirstReady.phase, GamePhase.GameOver)
    assertEquals(getPlayer(afterFirstReady, UID0).rematchDecision, Some(true))

    val restarted = decideRematch(afterFirstReady, USER_IDS.tail, true)
    assertEquals(restarted.phase, GamePhase.Start)
    assert(restarted.players.forall(_.rematchDecision.isEmpty))

  test("BJM: GameOver removes quitting players before restart (3pts)"):
    val basePlayers = targetingState.players.map(_.copy(isReady = false, rematchDecision = None))
    val gameOverState = targetingState.copy(
      phase = GamePhase.GameOver,
      players = basePlayers
    )
    val afterFirst = assertSingleRender:
      sm.transition(gameOverState)(UID0, Event.GameOverDecision(true))
    val afterQuit = assertSingleRender:
      sm.transition(afterFirst)(UID1, Event.GameOverDecision(false))
    val restarted = decideRematch(afterQuit, USER_IDS.drop(2), true)
    assertEquals(restarted.phase, GamePhase.Start)
    assert(!restarted.players.exists(_.userId == UID1))

  test("BJM: resolving the last turn jumps to GameOver and clears readiness (4pts)"):
    val basePlayer = getPlayer(targetingState, UID0)
    val survivor = basePlayer.copy(
      hp = 5,
      betAmountHp = 5,
      currentHand = List(
        Cards(Suit.Hearts, Values.Number(10), CardType.Normal),
        Cards(Suit.Clubs, Values.Number(9), CardType.Normal)
      ),
      totalPlayerHandScore = 19,
      isStanding = false,
      isReady = true
    )
    val defeated = targetingState.players
      .filter(_.userId != UID0)
      .map(_.copy(hp = 0, betAmountHp = 0, currentHand = List(), totalPlayerHandScore = 0, isStanding = true, isReady = true))

    val dealingState = GameState(
      phase = GamePhase.Dealing,
      players = survivor :: defeated,
      dealer = Dealer(
        masterDeck = generateDeck(),
        currentHand = List(
          Cards(Suit.Spades, Values.Number(10), CardType.Normal),
          Cards(Suit.Spades, Values.Number(6), CardType.Normal)
        ),
        totalDealerHandScrore = 16,
        dealerIsBusted = false
      ),
      currentPlayer = survivor,
      dealingOrder = Seq(survivor),
      pendingSaboteur = None,
      pendingSaboteurs = List(),
      roundNumber = targetingState.roundNumber,
      roundSummary = None,
      roundSummaryAck = Set()
    )

    val actions = sm.transition(dealingState)(survivor.userId, Event.Stand(true)) match
      case Success(seq) => seq
      case Failure(ex)  => fail(ex.getMessage)

    val renderedStates = actions.collect { case Action.Render(state: State) => state }
    val nextState = renderedStates.lastOption.getOrElse(fail("No render returned"))

    assertEquals(nextState.phase, GamePhase.GameOver)
    assert(nextState.players.forall(_.rematchDecision.isEmpty))

  test("BJM: Betting requires acknowledging next round popup (3pts)"):
    val summary = RoundSummaryData(
      1,
      List(UID0),
      List(),
      dealerHand = List(),
      dealerScore = 0,
      dealerBusted = false
    )
    val bettingWithSummary = targetingState.copy(
      phase = GamePhase.Betting,
      roundSummary = Some(summary),
      roundSummaryAck = Set(),
      players = targetingState.players.map(_.copy(betAmountHp = 0))
    )
    assertFailure[IllegalMoveException]:
      sm.transition(bettingWithSummary)(UID0, Event.PlaceBet(true, 5))

    val afterAck = assertSingleRender:
      sm.transition(bettingWithSummary)(UID0, Event.AcknowledgeNextRound)
    assert(afterAck.roundSummaryAck.contains(UID0))
    assert(afterAck.roundSummary.nonEmpty)

    val afterBet = assertSingleRender:
      sm.transition(afterAck)(UID0, Event.PlaceBet(true, 5))
    assertEquals(getPlayer(afterBet, UID0).betAmountHp, 5)

  test("BJM: round summary disappears after everyone acknowledges (2pts)"):
    val summary = RoundSummaryData(
      1,
      List(UID0),
      List(),
      dealerHand = List(),
      dealerScore = 0,
      dealerBusted = false
    )
    val bettingWithSummary = targetingState.copy(
      phase = GamePhase.Betting,
      roundSummary = Some(summary),
      roundSummaryAck = Set(),
      players = targetingState.players.map(_.copy(betAmountHp = 0))
    )
    val cleared = acknowledgeRound(bettingWithSummary, USER_IDS.filter(uid => targetingState.players.exists(p => p.userId == uid && p.hp > 0)))
    assert(cleared.roundSummary.isEmpty)

  test("BJM: project() shows correct yourPlayerView data (2pts)"):
    val view = sm.project(bettingState)(UID0)
    assertEquals(view.yourPlayerView.userId, UID0)
    assertEquals(view.yourPlayerView.hp, 20)
    assert(view.yourPlayerView.currentHand.isEmpty)

  test("BJM: project() shows correct number of opponents (1pt)"):
    val view = sm.project(bettingState)(UID0)
    assertEquals(view.opponentView.length, USER_IDS.length - 1)

  test("BJM: project() does not include yourself in opponents (1pt)"):
    val view = sm.project(bettingState)(UID0)
    assert(!view.opponentView.exists(_.userId == UID0))

  test("BJM: project() shows dealer state (1pt)"):
    val view = sm.project(bettingState)(UID0)
    assert(view.dealerView.currentHand.isEmpty)
    assertEquals(view.dealerView.totalDealerHandScrore, 0)

  test("BJM: project() is consistent for all players (2pts)"):
    val views = USER_IDS.map(uid => sm.project(bettingState)(uid))
    val phases = views.map(_.currentPhase).toSet
    assertEquals(phases.size, 1) // All see same phase
    
    val dealerHands = views.map(_.dealerView.currentHand.length).toSet
    assertEquals(dealerHands.size, 1) // All see same dealer hand

  test("BJM: project() updates after state transitions (2pts)"):
    val viewBefore = sm.project(bettingState)(UID0)
    assert(viewBefore.possibleActions.nonEmpty)
    
    val stateAfterBet = assertSingleRender:
      sm.transition(bettingState)(UID0, Event.PlaceBet(true, 10))
    
    val viewAfter = sm.project(stateAfterBet)(UID0)
    assertEquals(viewAfter.yourPlayerView.betAmountHp, 10)
    assert(viewAfter.possibleActions.isEmpty) // No more actions after betting

  test("BJM: project() reflects busted state (2pts)"):
    val bustedPlayer = getPlayer(targetingState, UID0).copy(totalPlayerHandScore = 22)
    val dealingState = targetingState.copy(
      phase = GamePhase.Dealing,
      currentPlayer = bustedPlayer,
      players = targetingState.players.map(p => if p.userId == UID0 then bustedPlayer else p)
    )
    
    val view = sm.project(dealingState)(UID0)
    assert(view.possibleActions.isEmpty) // No actions when busted

  test("BJM: project() works for dead players (1pt)"):
    val deadPlayer = getPlayer(targetingState, UID0).copy(hp = 0)
    val stateWithDead = targetingState.copy(
      players = targetingState.players.map(p => if p.userId == UID0 then deadPlayer else p)
    )
    
    val view = sm.project(stateWithDead)(UID0)
    assertEquals(view.yourPlayerView.hp, 0)
    assert(view.possibleActions.isEmpty) // Dead players have no actions

  // Helper method to test round-trip encoding/decoding
  extension [T](value: T)
    def testWire(using format: WireFormat[T]): Unit =
      val encoded = format.encode(value)
      val decoded = format.decode(encoded)
      assertEquals(decoded, Success(value))

  // ========== Suit Tests ==========
  test("Suit: Encode all variants"):
    assertEquals(suitFormat.encode(Suit.Hearts), ujson.Str("Hearts"))
    assertEquals(suitFormat.encode(Suit.Diamonds), ujson.Str("Diamonds"))
    assertEquals(suitFormat.encode(Suit.Clubs), ujson.Str("Clubs"))
    assertEquals(suitFormat.encode(Suit.Spades), ujson.Str("Spades"))

  test("Suit: Decode all variants"):
    assertEquals(suitFormat.decode(ujson.Str("Hearts")), Success(Suit.Hearts))
    assertEquals(suitFormat.decode(ujson.Str("Diamonds")), Success(Suit.Diamonds))
    assertEquals(suitFormat.decode(ujson.Str("Clubs")), Success(Suit.Clubs))
    assertEquals(suitFormat.decode(ujson.Str("Spades")), Success(Suit.Spades))

  test("Suit: Round-trip all variants"):
    for suit <- Suit.values do
      suit.testWire(using suitFormat)

  test("Suit: Decode invalid string"):
    assert(suitFormat.decode(ujson.Str("InvalidSuit")).isFailure)

  test("Suit: Decode wrong JSON type"):
    assert(suitFormat.decode(ujson.Num(42)).isFailure)
    assert(suitFormat.decode(ujson.Bool(true)).isFailure)
    assert(suitFormat.decode(ujson.Null).isFailure)

  // ========== CardType Tests ==========
  test("CardType: Encode all variants"):
    assertEquals(cardTypeFormat.encode(CardType.Saboteur), ujson.Str("Saboteur"))
    assertEquals(cardTypeFormat.encode(CardType.WildAce), ujson.Str("WildAce"))
    assertEquals(cardTypeFormat.encode(CardType.Vanguard), ujson.Str("Vanguard"))
    assertEquals(cardTypeFormat.encode(CardType.Normal), ujson.Str("Normal"))

  test("CardType: Decode all variants"):
    assertEquals(cardTypeFormat.decode(ujson.Str("Saboteur")), Success(CardType.Saboteur))
    assertEquals(cardTypeFormat.decode(ujson.Str("WildAce")), Success(CardType.WildAce))
    assertEquals(cardTypeFormat.decode(ujson.Str("Vanguard")), Success(CardType.Vanguard))
    assertEquals(cardTypeFormat.decode(ujson.Str("Normal")), Success(CardType.Normal))

  test("CardType: Round-trip all variants"):
    for cardType <- CardType.values do
      cardType.testWire(using cardTypeFormat)

  test("CardType: Decode invalid string"):
    assert(cardTypeFormat.decode(ujson.Str("InvalidType")).isFailure)

  // ========== Values Tests ==========
  test("Values: Encode face cards"):
    assertEquals(valuesFormat.encode(Values.Ace), ujson.Str("Ace"))
    assertEquals(valuesFormat.encode(Values.King), ujson.Str("King"))
    assertEquals(valuesFormat.encode(Values.Queen), ujson.Str("Queen"))
    assertEquals(valuesFormat.encode(Values.Jack), ujson.Str("Jack"))

  test("Values: Encode number cards"):
    assertEquals(valuesFormat.encode(Values.Number(2)), ujson.Obj("Number" -> ujson.Num(2)))
    assertEquals(valuesFormat.encode(Values.Number(10)), ujson.Obj("Number" -> ujson.Num(10)))

  test("Values: Decode face cards"):
    assertEquals(valuesFormat.decode(ujson.Str("Ace")), Success(Values.Ace))
    assertEquals(valuesFormat.decode(ujson.Str("King")), Success(Values.King))
    assertEquals(valuesFormat.decode(ujson.Str("Queen")), Success(Values.Queen))
    assertEquals(valuesFormat.decode(ujson.Str("Jack")), Success(Values.Jack))

  test("Values: Decode number cards"):
    assertEquals(valuesFormat.decode(ujson.Obj("Number" -> ujson.Num(2))), Success(Values.Number(2)))
    assertEquals(valuesFormat.decode(ujson.Obj("Number" -> ujson.Num(10))), Success(Values.Number(10)))

  test("Values: Round-trip face cards"):
    Values.Ace.testWire(using valuesFormat)
    Values.King.testWire(using valuesFormat)
    Values.Queen.testWire(using valuesFormat)
    Values.Jack.testWire(using valuesFormat)

  test("Values: Round-trip number cards"):
    for n <- 1 to 13 do
      Values.Number(n).testWire(using valuesFormat)

  test("Values: Edge case numbers"):
    Values.Number(0).testWire(using valuesFormat)
    Values.Number(-1).testWire(using valuesFormat)
    Values.Number(100).testWire(using valuesFormat)

  test("Values: Decode invalid string"):
    assert(valuesFormat.decode(ujson.Str("InvalidValue")).isFailure)

  test("Values: Decode wrong JSON type"):
    assert(valuesFormat.decode(ujson.Num(5)).isFailure)
    assert(valuesFormat.decode(ujson.Bool(true)).isFailure)
    assert(valuesFormat.decode(ujson.Null).isFailure)

  // ========== Cards Tests ==========
  test("Cards: Encode normal card"):
    val card = Cards(Suit.Hearts, Values.Ace, CardType.Normal)
    val encoded = cardFormat.encode(card)
    assertEquals(encoded("suit"), ujson.Str("Hearts"))
    assertEquals(encoded("value"), ujson.Str("Ace"))
    assertEquals(encoded("typeCard"), ujson.Str("Normal"))

  test("Cards: Encode special cards"):
    val saboteur = Cards(Suit.Spades, Values.King, CardType.Saboteur)
    saboteur.testWire(using cardFormat)
    
    val wildAce = Cards(Suit.Diamonds, Values.Ace, CardType.WildAce)
    wildAce.testWire(using cardFormat)
    
    val vanguard = Cards(Suit.Clubs, Values.Queen, CardType.Vanguard)
    vanguard.testWire(using cardFormat)

  test("Cards: Encode number card"):
    val card = Cards(Suit.Hearts, Values.Number(7), CardType.Normal)
    card.testWire(using cardFormat)

  test("Cards: Round-trip all combinations"):
    for
      suit <- Suit.values
      cardType <- CardType.values
    do
      Cards(suit, Values.Ace, cardType).testWire(using cardFormat)
      Cards(suit, Values.Number(5), cardType).testWire(using cardFormat)

  test("Cards: Decode missing fields"):
    val incomplete = ujson.Obj("suit" -> ujson.Str("Hearts"))
    assert(cardFormat.decode(incomplete).isFailure)

  // ========== Hand Tests ==========
  test("Hand: Encode empty hand"):
    val emptyHand: Hand = List.empty
    assertEquals(handFormat.encode(emptyHand), ujson.Arr())

  test("Hand: Encode single card"):
    val hand: Hand = List(Cards(Suit.Hearts, Values.Ace, CardType.Normal))
    val encoded = handFormat.encode(hand)
    assertEquals(encoded.arr.length, 1)

  test("Hand: Encode multiple cards"):
    val hand: Hand = List(
      Cards(Suit.Hearts, Values.Ace, CardType.WildAce),
      Cards(Suit.Spades, Values.Number(7), CardType.Normal),
      Cards(Suit.Diamonds, Values.King, CardType.Vanguard)
    )
    val encoded = handFormat.encode(hand)
    assertEquals(encoded.arr.length, 3)

  test("Hand: Round-trip empty hand"):
    val emptyHand: Hand = List.empty
    emptyHand.testWire(using handFormat)

  test("Hand: Round-trip single card"):
    val hand: Hand = List(Cards(Suit.Hearts, Values.Ace, CardType.Normal))
    hand.testWire(using handFormat)

  test("Hand: Round-trip multiple cards"):
    val hand: Hand = List(
      Cards(Suit.Hearts, Values.Ace, CardType.WildAce),
      Cards(Suit.Spades, Values.Number(7), CardType.Normal),
      Cards(Suit.Diamonds, Values.King, CardType.Vanguard),
      Cards(Suit.Clubs, Values.Queen, CardType.Saboteur)
    )
    hand.testWire(using handFormat)

  test("Hand: Round-trip large hand"):
    val largeHand: Hand = (1 to 20).map(i => 
      Cards(Suit.Hearts, Values.Number(i % 13 + 1), CardType.Normal)
    ).toList
    largeHand.testWire(using handFormat)

  test("Hand: Decode invalid JSON type"):
    assert(handFormat.decode(ujson.Str("not an array")).isFailure)
    assert(handFormat.decode(ujson.Obj()).isFailure)

  // ========== Event Tests ==========
  test("Event: Hit encoding"):
    val event = Event.Hit(true)
    val encoded = eventFormat.encode(event)
    assertEquals(encoded("event"), ujson.Str("PlayerHits"))
    assertEquals(encoded("isHitting"), ujson.Bool(true))

  test("Event: Stand encoding"):
    val event = Event.Stand(false)
    val encoded = eventFormat.encode(event)
    assertEquals(encoded("event"), ujson.Str("PlayerStands"))
    assertEquals(encoded("isStanding"), ujson.Bool(false))

  test("Event: PlaceBet encoding"):
    val event = Event.PlaceBet(true, 50)
    val encoded = eventFormat.encode(event)
    assertEquals(encoded("event"), ujson.Str("PlayerPlacesBet"))
    assertEquals(encoded("isPlacingBet"), ujson.Bool(true))
    assertEquals(encoded("bettingAmount"), ujson.Num(50))

  test("Event: WildAceEvent encoding"):
    val event = Event.WildAceEvent(true, 11)
    val encoded = eventFormat.encode(event)
    assertEquals(encoded("event"), ujson.Str("PlayerHasWildAce"))
    assertEquals(encoded("hasWildAce"), ujson.Bool(true))
    assertEquals(encoded("randomisedValue"), ujson.Num(11))

  test("Event: SaboteurTargetChosen encoding"):
    val event = Event.SaboteurTargetChosen("player2")
    val encoded = eventFormat.encode(event)
    assertEquals(encoded("event"), ujson.Str("PlayerHasSaboteurAndTargetChosen"))
    assertEquals(encoded("targetOpponent"), ujson.Str("player2"))

  test("Event: VanguardEvent encoding"):
    val event = Event.VanguardEvent(true)
    val encoded = eventFormat.encode(event)
    assertEquals(encoded("event"), ujson.Str("PlayerHasVanguardInHand"))
    assertEquals(encoded("hasVanguard"), ujson.Bool(true))

  test("Event: Round-trip Hit"):
    Event.Hit(true).testWire(using eventFormat)
    Event.Hit(false).testWire(using eventFormat)

  test("Event: Round-trip Stand"):
    Event.Stand(true).testWire(using eventFormat)
    Event.Stand(false).testWire(using eventFormat)

  test("Event: Round-trip PlaceBet"):
    Event.PlaceBet(true, 0).testWire(using eventFormat)
    Event.PlaceBet(true, 100).testWire(using eventFormat)
    Event.PlaceBet(false, -10).testWire(using eventFormat)

  test("Event: Round-trip WildAceEvent"):
    Event.WildAceEvent(true, 1).testWire(using eventFormat)
    Event.WildAceEvent(false, 11).testWire(using eventFormat)

  test("Event: Round-trip SaboteurTargetChosen"):
    Event.SaboteurTargetChosen("player1").testWire(using eventFormat)
    Event.SaboteurTargetChosen("").testWire(using eventFormat)

  test("Event: Round-trip VanguardEvent"):
    Event.VanguardEvent(true).testWire(using eventFormat)
    Event.VanguardEvent(false).testWire(using eventFormat)

  test("Event: Decode invalid event type"):
    val invalid = ujson.Obj("event" -> ujson.Str("InvalidEvent"))
    assert(eventFormat.decode(invalid).isFailure)

  test("Event: Decode missing event field"):
    val invalid = ujson.Obj("isHitting" -> ujson.Bool(true))
    assert(eventFormat.decode(invalid).isFailure)

 // ========== Player Tests ==========
  test("Player: Encode basic player"):
    val hand = List(Cards(Suit.Hearts, Values.Ace, CardType.Normal))
    val opponent = createTestOpponent("player2")
    val player = opponent.copy(
      userId = "player1",
      targetPlayer = Some(opponent.userId),
      hp = 100,
      betAmountHp = 20,
      currentHand = hand,
      totalPlayerHandScore = 11,
      playerAction = Some(PlayerAction.Hit),
      lastRoundResult = Some(RoundResult.Win)
    )

    val encoded = playerFormat.encode(player)
    assertEquals(encoded("player"), ujson.Str("player1"))
    assertEquals(encoded("playerHp"), ujson.Num(100))
    assertEquals(encoded("bettedHpAmount"), ujson.Num(20))
    assertEquals(encoded("totalPlayerHandScore"), ujson.Num(11))



  // ========== Error Handling Tests ==========
  test("Error: Malformed JSON"):
    assert(playerFormat.decode(ujson.Str("not a player")).isFailure)
    assert(eventFormat.decode(ujson.Num(42)).isFailure)
    assert(handFormat.decode(ujson.Bool(true)).isFailure)

  test("Error: Missing required fields"):
    val incompletePlayer = ujson.Obj(
      "player" -> ujson.Str("p1"),
      "playerHp" -> ujson.Num(100)
      // Missing other required fields
    )
    assert(playerFormat.decode(incompletePlayer).isFailure)

  test("Error: Wrong field types"):
    val wrongTypes = ujson.Obj(
      "player" -> ujson.Num(123), // Should be string
      "playerHp" -> ujson.Str("hundred"), // Should be number
      "hasVanguardShield" -> ujson.Str("yes") // Should be boolean
    )
    assert(playerFormat.decode(wrongTypes).isFailure)

  test("Error: Invalid enum values"):
    val invalidSuit = ujson.Str("InvalidSuit")
    assert(suitFormat.decode(invalidSuit).isFailure)
    
    val invalidCardType = ujson.Str("SuperCard")
    assert(cardTypeFormat.decode(invalidCardType).isFailure)

  // ========== Equality Tests ==========
  test("Equality: Different events are not equal"):
    assertNotEquals(Event.Hit(true), Event.Hit(false))
    assertNotEquals(Event.Hit(true), Event.Stand(true))
    assertNotEquals(Event.PlaceBet(true, 50), Event.PlaceBet(true, 60))

  test("Equality: Different cards are not equal"):
    val c1 = Cards(Suit.Hearts, Values.Ace, CardType.Normal)
    val c2 = Cards(Suit.Spades, Values.Ace, CardType.Normal)
    assertNotEquals(c1, c2)

  test("Equality: Different hands are not equal"):
    val h1 = List(Cards(Suit.Hearts, Values.Ace, CardType.Normal))
    val h2 = List(Cards(Suit.Hearts, Values.King, CardType.Normal))
    assertNotEquals(h1, h2)

  val logic = new Logic()

  def createTestState(players: List[Player], deck: Deck, currentPlayer: Player): State =
        GameState(
            phase = GamePhase.Dealing,
            players = players,
            dealer = Dealer(deck, List(), 0, false),
            currentPlayer = currentPlayer,
            dealingOrder = players,
            pendingSaboteur = None,
            pendingSaboteurs = List(),
            roundNumber = 1,
            roundSummary = None,
            roundSummaryAck = Set()
        )
    
  val saboteur = Cards(Suit.Hearts, Values.Jack, CardType.Saboteur)
  val ace = Cards(Suit.Spades, Values.Ace, CardType.Normal)
  val ten = Cards(Suit.Clubs, Values.Number(10), CardType.Normal)
  val five = Cards(Suit.Diamonds, Values.Number(5), CardType.Normal)
  
  test("Saboteur skipped when someone already has one"):
      val p1 = Player("p1", None, 20, true, false, 2, 
          List(saboteur, five), 15, None, false, false, false, None, None)
      val p2 = Player("p2", None, 20, true, false, 2,
          List(five, five), 10, None, false, false, false, None, None)
      
      val deck = List(saboteur, ace, ten)
      val state = createTestState(List(p1, p2), deck, p2)
      
      val (card, newDeck) = logic.drawValidCard(state, p2, deck, 0)
      
      assert(card == ace, "Should skip saboteur and draw ace")
      assert(newDeck == List(ten, saboteur), "Saboteur should be at end")
  
  test("Saboteur skipped when it would bust player"):
      val p1 = Player("p1", None, 20, true, false, 2,
          List(ten, five), 15, None, false, false, false, None, None) // Hard 15
      val p2 = Player("p2", None, 20, true, false, 2,
          List(five, five), 10, None, false, false, false, None, None)
      
      val deck = List(saboteur, ace)
      val state = createTestState(List(p1, p2), deck, p1)
      
      val (card, newDeck) = logic.drawValidCard(state, p1, deck, 0)
      
      assert(card == ace, "Should skip saboteur that would bust")
      assert(newDeck == List(saboteur), "Saboteur should be at end")
  
  test("Saboteur skipped when no valid targets"):
      val p1 = Player("p1", None, 20, true, false, 2,
          List(five, five), 10, None, false, false, false, None, None)
      val p2 = Player("p2", None, 20, true, true, 2, // Standing
          List(ten, five), 15, Some(PlayerAction.Stand), false, false, false, None, None)
      
      val deck = List(saboteur, ace)
      val state = createTestState(List(p1, p2), deck, p1)
      
      val (card, newDeck) = logic.drawValidCard(state, p1, deck, 0)
      
      assert(card == ace, "Should skip saboteur with no targets")
      assert(newDeck == List(saboteur), "Saboteur should be at end")
  
  test("Saboteur allowed when conditions are met"):
      val p1 = Player("p1", None, 20, true, false, 2,
          List(five, five), 10, None, false, false, false, None, None) // Won't bust
      val p2 = Player("p2", None, 20, true, false, 2, // Valid target
          List(ten, five), 15, None, false, false, false, None, None)
      
      val deck = List(saboteur, ace)
      val state = createTestState(List(p1, p2), deck, p1)
      
      val (card, newDeck) = logic.drawValidCard(state, p1, deck, 0)
      
      assert(card == saboteur, "Should allow saboteur")
      assert(newDeck == List(ace), "Remaining cards in deck")
