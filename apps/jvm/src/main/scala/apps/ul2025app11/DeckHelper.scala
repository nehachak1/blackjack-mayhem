package apps.ul2025app11

import cs214.webapp.*
import cs214.webapp.server.{StateMachine}
import ujson.Value

import scala.annotation.unused
import scala.util.{Random, Try, Success, Failure}
import scala.annotation.targetName
import scala.math.ceil



/**
 * Adds random Mayhem cards to a deck.
 * Converts Normal cards to Mayhem variants based on type codes:
 * - Type 0: Converts first Ace to WildAce
 * - Type 1: Converts first 10 to Vanguard
 * - Type 2: Converts first Jack to Saboteur
 * 
 * @param deck The deck to modify
 * @param a First Mayhem type (0-2)
 * @param b Second Mayhem type (0-2)
 * @return Deck with up to 2 Mayhem cards added
 */
def addMayhemCards(deck: Deck, a: Int, b: Int): Deck =
    require(a >= 0 && a <= 2, "Mayhem type must be 0, 1, or 2")
    require(b >= 0 && b <= 2, "Mayhem type must be 0, 1, or 2")

        /**
        * Recursively finds and converts the first matching card to Mayhem type.
        * @param deck Current deck
        * @param a Mayhem type code
        * @return Deck with one card converted to Mayhem
        */
        def addSingleMayhem(deck: Deck, a: Int): Deck =
            deck match
                case Nil => Nil
                case x :: xs => 
                    a match
                        case 0 => 
                            // Convert first Normal Ace to WildAce
                            x match
                                case Cards(
                                    y, 
                                    Values.Ace, 
                                    CardType.Normal) => 
                                        Cards(y, Values.Ace, CardType.WildAce) :: xs
                                case _ => x :: addSingleMayhem(xs, a)
                        case 1 => 
                            // Convert first Normal 10 to Vanguard
                            x match
                                case Cards(
                                    y, 
                                    Values.Number(10), 
                                    CardType.Normal) => 
                                        Cards(y, Values.Number(10), CardType.Vanguard) :: xs
                                case _ => x :: addSingleMayhem(xs, a)    
                        case 2 => 
                            // Convert first Normal Jack to Saboteur (additional to Hearts Jack)
                            x match
                                case Cards(
                                    y, 
                                    Values.Jack, 
                                    CardType.Normal) => 
                                        Cards(y, Values.Jack, CardType.Saboteur) :: xs
                                case _ => x :: addSingleMayhem(xs, a)
                        case _ => throw new IllegalArgumentException()
        
        // Apply both Mayhem conversions sequentially
        addSingleMayhem(addSingleMayhem(deck, a), b)

/**
 * Generates a new shuffled deck with random Mayhem cards.
 * Process:
 * 1. Start with default 52-card deck
 * 2. Shuffle the deck
 * 3. Add 0-2 random Mayhem cards by converting Normal cards
 * 
 * The default deck already contains:
 * - Hearts Jack as Saboteur
 * - Diamonds 10 as Vanguard  
 * - Spades Ace as WildAce
 * 
 * This function adds 0-2 additional Mayhem cards by converting other Normal cards.
 * 
 * @return New shuffled deck with Mayhem cards
 */                
def generateDeck(): Deck =
    val rng = new scala.util.Random()
    val finDeck: Deck = rng.shuffle(defaultDeck)
    val (a, b) = (rng.nextInt(3), rng.nextInt(3))
    addMayhemCards(finDeck, a, b)

/**
 * Default 52-card deck with base Mayhem cards.
 * 
 * Base Mayhem cards (always present):
 * - Hearts Jack: Saboteur (forces opponent to redraw)
 * - Diamonds 10: Vanguard (shields from one attack)
 * - Spades Ace: WildAce (random value 5-11)
 * 
 * All other cards are Normal type initially.
 * The generateDeck() function may convert 0-2 additional cards to Mayhem variants.
 */
val defaultDeck: Deck = List(
    // Hearts suit
    Cards(Suit.Hearts, Values.Number(2), CardType.Normal),
    Cards(Suit.Hearts, Values.Number(3), CardType.Normal),
    Cards(Suit.Hearts, Values.Number(4), CardType.Normal),
    Cards(Suit.Hearts, Values.Number(5), CardType.Normal),
    Cards(Suit.Hearts, Values.Number(6), CardType.Normal),
    Cards(Suit.Hearts, Values.Number(7), CardType.Normal),
    Cards(Suit.Hearts, Values.Number(8), CardType.Normal),
    Cards(Suit.Hearts, Values.Number(9), CardType.Normal),
    Cards(Suit.Hearts, Values.Number(10), CardType.Normal),
    Cards(Suit.Hearts, Values.Jack, CardType.Saboteur), // Base Saboteur
    Cards(Suit.Hearts, Values.Queen, CardType.Normal),
    Cards(Suit.Hearts, Values.King, CardType.Normal),
    Cards(Suit.Hearts, Values.Ace, CardType.Normal),
    // Diamonds suit
    Cards(Suit.Diamonds, Values.Number(2), CardType.Normal),
    Cards(Suit.Diamonds, Values.Number(3), CardType.Normal),
    Cards(Suit.Diamonds, Values.Number(4), CardType.Normal),
    Cards(Suit.Diamonds, Values.Number(5), CardType.Normal),
    Cards(Suit.Diamonds, Values.Number(6), CardType.Normal),
    Cards(Suit.Diamonds, Values.Number(7), CardType.Normal),
    Cards(Suit.Diamonds, Values.Number(8), CardType.Normal),
    Cards(Suit.Diamonds, Values.Number(9), CardType.Normal),
    Cards(Suit.Diamonds, Values.Number(10), CardType.Vanguard), // Base Vanguard
    Cards(Suit.Diamonds, Values.Jack, CardType.Normal),
    Cards(Suit.Diamonds, Values.Queen, CardType.Normal),
    Cards(Suit.Diamonds, Values.King, CardType.Normal),
    Cards(Suit.Diamonds, Values.Ace, CardType.Normal),
    // Spades suit
    Cards(Suit.Spades, Values.Number(2), CardType.Normal),
    Cards(Suit.Spades, Values.Number(3), CardType.Normal),
    Cards(Suit.Spades, Values.Number(4), CardType.Normal),
    Cards(Suit.Spades, Values.Number(5), CardType.Normal),
    Cards(Suit.Spades, Values.Number(6), CardType.Normal),
    Cards(Suit.Spades, Values.Number(7), CardType.Normal),
    Cards(Suit.Spades, Values.Number(8), CardType.Normal),
    Cards(Suit.Spades, Values.Number(9), CardType.Normal),
    Cards(Suit.Spades, Values.Number(10), CardType.Normal),
    Cards(Suit.Spades, Values.Jack, CardType.Normal),
    Cards(Suit.Spades, Values.Queen, CardType.Normal),
    Cards(Suit.Spades, Values.King, CardType.Normal),
    Cards(Suit.Spades, Values.Ace, CardType.WildAce), // Base WildAce
    // Clubs suit
    Cards(Suit.Clubs, Values.Number(2), CardType.Normal),
    Cards(Suit.Clubs, Values.Number(3), CardType.Normal),
    Cards(Suit.Clubs, Values.Number(4), CardType.Normal),
    Cards(Suit.Clubs, Values.Number(5), CardType.Normal),
    Cards(Suit.Clubs, Values.Number(6), CardType.Normal),
    Cards(Suit.Clubs, Values.Number(7), CardType.Normal),
    Cards(Suit.Clubs, Values.Number(8), CardType.Normal),
    Cards(Suit.Clubs, Values.Number(9), CardType.Normal),
    Cards(Suit.Clubs, Values.Number(10), CardType.Normal),
    Cards(Suit.Clubs, Values.Jack, CardType.Normal),
    Cards(Suit.Clubs, Values.Queen, CardType.Normal),
    Cards(Suit.Clubs, Values.King, CardType.Normal),
    Cards(Suit.Clubs, Values.Ace, CardType.Normal),       
    )
