# Blackjack Mayhem

> A real-time multiplayer card game where you bet your health points on blackjack hands and attack your opponents.

![Game mockup 1](mockups/app1.png)
![Game mockup 2](mockups/app2.png)

*Design mockups of the game.*

## Overview

Two to four players start with 20 health points (HP) each. Every round, you bet some of your HP, choose an opponent and play a blackjack hand against the dealer. If you win, your target takes damage equal to your bet. The last player alive wins.

The server handles all the game logic, and the browser client shows the current state and updates live.

## Features

- Real-time matches for two to four players
- Betting, targeting, dealing and rematch phases
- Three special Mayhem cards:
  - **Saboteur:** forces your target to hit while you stand
  - **Wild Ace:** takes a random value from 5 to 11
  - **Vanguard:** shields you if your hand wins
- Server-side rules, so clients can't cheat

## Tech Stack

Scala 3, Scala.js, sbt, ScalaTags, CSS

## How to Run

You need a JDK and [sbt](https://www.scala-sbt.org).

```bash
git clone https://github.com/nehachak1/Blackjack-Mayhem.git
cd Blackjack-Mayhem
sbt run
```

Open the address shown in the terminal, then create or join a lobby. The game starts once at least two players are ready.

The build downloads the CS-214 web app library from EPFL's GitLab, so it only works if you can access that server.

## Project Structure

```text
├── apps/
│   ├── jvm/       server: game logic, card images and tests
│   ├── js/        browser client
│   └── shared/    types and messages used by both
├── mockups/       design mockups
└── build.sbt
```

## Team

- **Neha (frontend):** core interface and animations, including buttons, card and status displays, HP counters, betting input and round indicators. Also opponent popups and player selection.
- **Yigit (frontend):** classes and drawables for the web app, and the mockups
- **Vali (backend):** overall backend architecture, integration with the frontend, initial state and unit tests
- **Ferit (backend):** state transitions and projections, card and deck management

## Course Context

Built for **CS-214 Software Construction** at EPFL.
