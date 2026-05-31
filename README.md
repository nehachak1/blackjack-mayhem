# Proposal

The basic idea is a turn-based card game, with additional special cards that give powerups and additional functionalities that enable the players (2-4) to interact with one another. 
This interaction is manifested through the ability to select an opponent to attack and inflict damage on their health points. 
The damage infliction system between players will be done through the ability of betting your currently available health points. 
The ability to attack anyone will only be enabled if the player has won the round (his hand is <= 21 && his hand > dealer's hand). 
We will be using blackjack cards as a base, with our own three custom cards, in addition, that enable powerups

# User Stories
As a player, when I am in a multiplayer match, I want to play a turn-based blackjack-style card game so that I can compete directly against other players.

As a player, when I win a hand, I want to bet my health points and choose an opponent to attack so that my decisions directly affect other players’ outcomes.

As a player, when other players take actions, I want to see the game update in real time so that the match feels interactive and competitive.

# Requirements
The application is a multiplayer, turn-based card game inspired by Blackjack, designed for two to four players. Each player has a fixed amount of health points (HP), which are wagered during each round. At the start of a hand, players place a bet and select an opponent to attack if they win. The game follows standard Blackjack mechanics for dealing and evaluating hands, and players may choose to hit or stand on their turn. If a player wins against the dealer, they deal damage equal to their bet to the selected opponent and recover part of their wager, while losing or busting results in no damage dealt.

To introduce strategic variety and player interaction, the game includes special “Mayhem Cards” that modify normal gameplay. These cards are mixed into the deck and can either trigger immediate effects when dealt or conditional effects when a player wins a hand. The game enforces rules to prevent softlocks and ensure that players are always able to continue playing, even at low health. Players are eliminated when their health reaches zero, and rounds continue until only one player remains.

The game is implemented as a real-time web application with a client–server architecture. All game logic, including card dealing, hand evaluation, turn order, and win conditions, is handled server-side to ensure fairness and prevent cheating. The client displays the current game state, including player hands, health points, available actions, and round results, and updates instantly as players take actions. The user interface is designed to be intuitive for players familiar with Blackjack, with clear buttons and visual feedback indicating valid actions and game state changes.

# Roles - 
Ferit (Backend) - Handles the transition & projection states, including the subsequent card & deck management, according to the rules of the game.
Vali (Backend) - Sets up the overarching backend logic architecture & integration between the two sides (backend & frontend) of the project, as well as initialising the initial state of the state machine.
		Creates unit tests for the initial, transition and projection states.
Yigit (Frontend) - Creates the classes and drawables to be used in frontend within the scope of the webapp. Responsible for the drawing of project mockups.
Neha (Frontend) - Implements core frontend UI elements and animations, including buttons, card and status displays, HP counters, betting input, and round indicators. 
		Handles opponent popups, player labels, and betting displays, and contributes to frontend logic for player-selection flows

# Mockups - 
![App 1 Mockup](mockups/app1.png)
![App 2 Mockup](mockups/app2.png)

# Getting Started/User Manual
To start the app, open the web application in your browser and create or join a game lobby. Once at least two players, and maximum four player, are in the lobby, the game can be started when each player clicks "Ready". Each round begins with players betting a portion of their health points, before choosing who to target. During your turn, use the on-screen buttons to hit or stand, and the game will automatically resolve the round, apply any special card effects, and update all players in real time until a winner is determined.
