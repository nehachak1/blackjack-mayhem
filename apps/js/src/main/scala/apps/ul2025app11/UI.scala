package apps.ul2025app11

import cs214.webapp.*
import cs214.webapp.client.*
import cs214.webapp.client.graphics.WebClientAppInstance
import org.scalajs.dom
import org.scalajs.dom.html
import scalatags.JsDom.all.*
import scalatags.JsDom.tags2
import scala.scalajs.js.annotation.JSExportTopLevel
import scala.scalajs.js.timers.{SetIntervalHandle, clearInterval, setInterval, setTimeout}

/** HTML UI entry point wired to the Scala.js runtime. */
@JSExportTopLevel("ul2025app11")
object UI extends WSClientApp:
  /** Identifier used when the backend references this app. */
  def appId: String = "ul2025app11"

  /** Identifier matching the template node in `index.html`. */
  def uiId: String  = "html"

  /** Creates the client UI instance and attaches it to the DOM target. */
  def init(userId: UserId, sendMessage: ujson.Value => Unit, target: dom.Element): ClientAppInstance =
    require(userId != null, "userId cannot be null")
    require(sendMessage != null, "sendMessage cannot be null")
    require(target != null, "target cannot be null")
    target.setAttribute("style", "width:100vw;height:100vh;margin:0;padding:0;overflow:hidden;")
    UIInstance(userId, sendMessage, target)
      .ensuring(_ != null, "init must return a UI instance")

/** Concrete implementation of the Blackjack Mayhem UI. */
class UIInstance(userId: UserId, sendMessage: ujson.Value => Unit, target: dom.Element)
    extends WebClientAppInstance[Event, View](userId, sendMessage, target):

  override val wire = apps.ul2025app11.Wire

  private val mayhemAssets: Map[CardType, String] = Map(
    CardType.WildAce   -> "/static/cards/mayhem_wildace.png",
    CardType.Vanguard  -> "/static/cards/mayhem_vanguard.png",
    CardType.Saboteur  -> "/static/cards/mayhem_saboteur.png"
  )

  private val styles = tags2.style(
    raw("""
      |@keyframes round-end-box-pop {
      | 0% {translate: 0px 220%; scale:0.7; opacity:0;}
      | 20% {translate: 0px 200%; scale:1;opacity:1;}
      | 80% {translate: 0px 200%; scale:1;opacity:1;}
      | 100% {translate: 0px 200%; scale:1;opacity:0;}
      |}
      |@keyframes round-start-banner-move {
      |  0% { transform: translate(-20%,-50%) scale(1); opacity:0;}
      |  10%,80% { transform: translate(-20%,-50%) scale(1); opacity:1;}
      |  100% { transform: translate(-20%, -380%) scale(0.3); opacity:1;}
      |}
      |@keyframes bgShift {
      |  0% { background-position: 0% 100%; rotate: 45deg;}
      |  50% { background-position: 50% 10  0%; rotate: 45deg;}
      |  100% { background-position: 100% 100%; rotate: 45deg;}
      |}
      |
      |.action-note {
      |  color: rgba(255,255,255,0.6);
      |  font-size: 0.9rem;
      |}
      |
      |@keyframes dropIn {
      |  0%   { transform: translateY(-80px) scale(0.9); opacity: 0; }
      |  100% { transform: translateY(0) scale(1); opacity: 1; }
      |}
      |
      |@keyframes badgePop {
      |  0% { transform: scale(0.7); opacity: 0; }
      |  70% { transform: scale(1.08); opacity: 1; }
      |  100% { transform: scale(1); opacity: 1; }
      |}
      |
      |.pixel-root {
      |  font-family: 'Press Start 2P', 'VT323', monospace;
      |  min-height: 100vh;
      |  display: flex;
      |  justify-content: center;
      |  align-items: flex-start;
      |  color: #f6f2ff;
      |  overflow-y: auto;
      |  padding: 32px 0 48px;
      |  margin: 0px, 7%
      |}
      |.pixel-root.eliminated-view::after {
      |  content: "";
      |  position: fixed;
      |  inset: 0;
      |  background: rgba(4,6,15,0.45);
      |  pointer-events: none;
      |  z-index: 5;
      |}
      .pixel-bg{
      |  position: fixed;
      |  inset: 0;
      |  width: 500%;
      |  margin: -100% -100%;
      |  background-repeat: repeat;
      |  image-rendering: pixelated;
      |  animation: bgShift 50s linear infinite;
      |  z-index: -1;
      |  background-image: url('/static/ui/background.png');
      |}
      |
      |
      |.game-over-panel {
      |  display: flex;
      |  flex-direction: column;
      |  gap: 1.5rem;
      |  align-items: stretch;
      |}
      |
      |.victory-panel {
      |  position: relative;
      |  padding: 2.5rem 2.75rem;
      |  border-radius: 36px;
      |  border: 2px solid rgba(255,255,255,0.15);
      |  background: radial-gradient(circle at 35% 15%, rgba(79,91,146,0.96), rgba(12,16,34,0.96));
      |  box-shadow: 0 25px 60px rgba(0,0,0,0.55);
      |  min-height: 220px;
      |  z-index: 40;
      |}
      |
      |.victory-atmosphere {
      |  pointer-events: none;
      |  position: fixed;
      |  inset: 0;
      |  display: flex;
      |  justify-content: center;
      |  align-items: center;
      |  z-index: 10;
      |}
      |
      |.victory-popper {
      |  width: min(140vw, 2600px);
      |  image-rendering: pixelated;
      |  opacity: 0;
      |  filter: drop-shadow(0 20px 45px rgba(0,0,0,0.55));
      |  animation:
      |    popperEnter 0.8s ease-out forwards,
      |    popperFloat 4s ease-in-out 1s infinite alternate;
      |}
      |
      |@keyframes popperEnter {
      |  0% { transform: translateY(20%) scale(0.6); opacity: 0; }
      |  100% { transform: translateY(0) scale(1); opacity: 0.95; }
      |}
      |
      |@keyframes popperFloat {
      |  0% { transform: translateY(0) scale(1); }
      |  100% { transform: translateY(-10px) scale(1.02); }
      |}
      |
      |.victory-panel__content {
      |  position: relative;
      |  text-align: center;
      |  display: flex;
      |  flex-direction: column;
      |  gap: 0.75rem;
      |  letter-spacing: 0.08em;
      |}
      |
      |.victory-panel__eyebrow {
      |  font-size: 0.9rem;
      |  color: rgba(255,255,255,0.7);
      |  text-transform: uppercase;
      |  letter-spacing: 0.3em;
      |}
      |
      |.victory-panel__title {
      |  font-size: 2.4rem;
      |  color: #fcd34d;
      |  text-shadow: 0 0 25px rgba(252,211,77,0.8);
      |}
      |
      |.victory-panel__stat {
      |  font-size: 1rem;
      |  color: rgba(255,255,255,0.92);
      |}
      |
      |.victory-panel__note {
      |  color: rgba(255,255,255,0.78);
      |  font-size: 0.85rem;
      |}
      |
      |.table-shell {
      |  width: 1080px;
      |  position: relative;
      |  padding: 28px 32px 32px;
      |  display: flex;
      |  flex-direction: column;
      |  gap: 24px;
      |  box-sizing: border-box;
      |}
      |
      |.round-pill {
      |  align-self: flex-end;
      |  background: rgba(13,17,36,0.75);
      |  padding: 0.6rem 1.7rem;
      |  border-radius: 999px;
      |  font-size: 0.85rem;
      |  letter-spacing: 0.08em;
      |  box-shadow: 0 8px 18px rgba(5,5,10,0.4);
      |}
      |
      |.dealer-stage {
      |  display: grid;
      |  grid-template-columns: 1fr 1.4fr 0.8fr;
      |  gap: 18px;
      |  align-items: center;
      |}
      |
      |.dealer-hand {
      |  /*background-image: url('/static/ui/dealer_frame.png');*/
      |  background-size: cover;
      |  background-position: center;
      |  min-height: 260px;
      |  display: flex;
      |  justify-content: center;
      |  align-items: center;
      |  padding: 18px;
      |}
      |
      |.dealer-banner {
      |  background: #2c815b;
      |  padding: 1.4rem;
      |  border-radius: 999px;
      |  display: flex;
      |  flex-direction: column;
      |  gap: 0.8rem;
      |  color: #f8f4d8;
      |  text-align: center;
      |  box-shadow: 0 8px 20px rgba(0,0,0,0.35);
      |}
      |
      |.banner-title {
      |  font-size: 1.75rem;
      |  letter-spacing: 0.08em;
      |}
      |
      |.banner-stats {
      |  display: flex;
      |  justify-content: center;
      |  gap: 1rem;
      |  font-size: 0.9rem;
      |  translate: 0% -45%;
      |}
      |
      |.deck-stack {
      |  height: 240px;
      |  position: relative;
      |  display: flex;
      |  justify-content: center;
      |  align-items: center;
      |}
      |
      |.deck-stack img {
      |  position: absolute;
      |  height: 240px;
      |  width: 180px;
      |  border-radius: 12px;
      |  box-shadow: 0 6px 12px rgba(0,0,0,0.35);
      |}
      |
      |.player-grid {
      |  display: grid;
      |  grid-template-columns: repeat(4, 1fr);
      |  gap: 16px;
      |}
      |
      |.player-frame {
      |  background: radial-gradient(circle at top, rgba(15,17,30,0.95), rgba(7,9,18,0.85));
      |  border-radius: 28px;
      |  padding: 1.2rem 1rem 1.5rem;
      |  box-shadow: inset 0 0 0 3px rgba(255,255,255,0.05);
      |  min-height: 300px;
      |  display: flex;
      |  flex-direction: column;
      |  gap: 0.75rem;
      |}
      |
      |.player-frame.eliminated {
      |  filter: grayscale(1) brightness(0.55);
      |  opacity: 0.65;
      |}
      |
      |.hp-label {
      |  background: #a12626;
      |  color: #ffe1d6;
      |  padding: 0.35rem 0.9rem;
      |  border-radius: 999px;
      |  letter-spacing: 0.08em;
      |  font-size: 0.8rem;
      |  width: fit-content;
      |}
      |
      |.heart-strip {
      |  display: flex;
      |  flex-wrap: wrap;
      |  gap: 0.35rem;
      |  margin-top: 0.25rem;
      |}
      |
      |.heart-sprite {
      |  width: 28px;
      |  height: 28px;
      |  image-rendering: pixelated;
      |  filter: drop-shadow(0 3px 6px rgba(0,0,0,0.55));
      |}
      |
      |.player-name {
      |  text-align: center;
      |  font-size: 0.95rem;
      |  margin-top: 0.5rem;
      |}
      |
      |.hand-window {
      |  background: rgba(10,12,24,0.85);
      |  border-radius: 22px;
      |  padding: 1rem;
      |  min-height: 220px;
      |  display: flex;
      |  justify-content: center;
      |  align-items: center;
      |  position: relative;
      |}
      |
      |.card-stack {
      |  width: 220px;
      |  height: 260px;
      |  position: relative;
      |}
      |
      |.card-stack img {
      |  position: absolute;
      |  width: 150px;
      |  height: 220px;
      |  border-radius: 12px;
      |  box-shadow: 0 6px 14px rgba(0,0,0,0.35);
      |  animation: dropIn 0.45s ease forwards;
      |  border: 4px solid rgba(0,0,0,0.15);
      |}
      |
      |.mayhem-chip {
      |  position: absolute;
      |  top: 12px;
      |  left: 50%;
      |  transform: translateX(-50%);
      |  background: rgba(206, 63, 63, 0.9);
      |  color: #ffe4d6;
      |  padding: 0.25rem 0.75rem;
      |  border-radius: 999px;
      |  font-size: 0.7rem;
      |  letter-spacing: 0.06em;
      |  box-shadow: 0 6px 14px rgba(0,0,0,0.4);
      |  z-index: 5;
      |  pointer-events: none;
      |}
      |
      |.status-badge {
      |  position: absolute;
      |  top: 50%;
      |  left: 50%;
      |  transform: translate(-50%, -50%);
      |  animation: badgePop 0.65s ease;
      |  pointer-events: none;
      |  z-index: 10;
      |}
      |
      |.status-badge img.badge-img {
      |  width: 180px;
      |  height: auto;
      |  display: block;
      |}
      |
      |.bet-board {
      |  display: flex;
      |  gap: 0.5rem;
      |  flex-wrap: wrap;
      |  font-size: 0.7rem;
      |}
      |
      |.bet-entry {
      |  background: rgba(0,0,0,0.35);
      |  border-radius: 10px;
      |  padding: 0.35rem 0.6rem;
      |  display: flex;
      |  gap: 0.4rem;
      |}
      |
      |.bets-row {
      |  display: flex;
      |  gap: 1rem;
      |  flex-wrap: wrap;
      |  align-items: stretch;
      |  width: 100%;
      |}
      |
      |.bets-strip {
      |  background: rgba(8,10,24,0.9);
      |  border-radius: 20px;
      |  padding: 0.9rem 1.1rem;
      |  box-shadow: inset 0 0 0 2px rgba(255,255,255,0.04);
      |  display: flex;
      |  flex-direction: column;
      |  gap: 0.6rem;
      |  flex: 2;
      |  min-width: 260px;
      |  max-width: 65%;
      |}
      |
      |.bets-strip h4 {
      |  margin: 0;
      |  font-size: 0.85rem;
      |  letter-spacing: 0.08em;
      |  color: #fef3c7;
      |}
      |
      |.bets-table {
      |  display: flex;
      |  flex-direction: column;
      |  gap: 0.45rem;
      |}
      |
      |.bet-row {
      |  display: flex;
      |  justify-content: space-between;
      |  align-items: center;
      |  background: rgba(255,255,255,0.04);
      |  border-radius: 12px;
      |  padding: 0.45rem 0.7rem;
      |  font-size: 0.8rem;
      |}
      |
      |.bet-player {
      |  display: flex;
      |  align-items: center;
      |  gap: 0.45rem;
      |}
      |
      |.bet-chip {
      |  width: 14px;
      |  height: 14px;
      |  border-radius: 999px;
      |  box-shadow: 0 0 8px rgba(0,0,0,0.45);
      |}
      |
      |.bet-you-tag {
      |  background: rgba(52,211,153,0.2);
      |  color: #34d399;
      |  border-radius: 999px;
      |  padding: 0 0.4rem;
      |  font-size: 0.65rem;
      |  letter-spacing: 0.05em;
      |}
      |
      |.bet-amount {
      |  font-weight: 600;
      |  color: #fef3c7;
      |}
      |
      |.dealer-info-card {
      |  flex: 1;
      |  min-width: 220px;
      |  background: rgba(8,10,24,0.85);
      |  border-radius: 20px;
      |  padding: 0.9rem 1.1rem;
      |  box-shadow: inset 0 0 0 2px rgba(255,255,255,0.04);
      |  display: flex;
      |  flex-direction: column;
      |  gap: 0.35rem;
      |}
      |
      |.dealer-info-card h4 {
      |  margin: 0;
      |  font-size: 0.85rem;
      |  letter-spacing: 0.08em;
      |  color: #fef3c7;
      |}
      |
      |.dealer-stat {
      |  display: flex;
      |  justify-content: space-between;
      |  font-size: 0.75rem;
      |  background: rgba(255,255,255,0.04);
      |  border-radius: 10px;
      |  padding: 0.35rem 0.6rem;
      |}
      |
      |.dealer-stat span:first-child {
      |  text-transform: uppercase;
      |  letter-spacing: 0.08em;
      |  color: rgba(255,255,255,0.6);
      |}
      |
      |.message-bar{
      |  background: rgba(5,6,15,0.9);
      |  border-radius: 32px;
      |  padding: 1rem 1.5rem;
      |  display: flex;
      |  justify-content: center;
      |  gap: 1rem;
      |  box-shadow: inset 0 0 0 3px rgba(255,255,255,0.05);
      |}
      |
      |.action-bar {
      |  background: rgba(5,6,15,0.9);
      |  border-radius: 32px;
      |  padding: 1rem 1.5rem;
      |  display: flex;
      |  justify-content: center;
      |  gap: 1rem;
      |  box-shadow: inset 0 0 0 3px rgba(255,255,255,0.05);
      |}
      |
      |.actions-panel {
      |  display: flex;
      |  align-items: center;
      |  gap: 1rem;
      |}
      |
      |
      |.lobby-btn {
      |  min-width: 200px;
      |  padding: 0.85rem 1.5rem;
      |  border-radius: 999px;
      |  border: none;
      |  font-size: 0.9rem;
      |  letter-spacing: 0.08em;
      |  font-weight: 700;
      |  box-shadow: 0 10px 20px rgba(0,0,0,0.35);
      |  transition: transform 0.15s ease, filter 0.15s ease;
      |}/*
      |.lobby-btn:disabled {
      |  background: #6b7280 !important;
      |  color: rgba(255,255,255,0.7) !important;
      |  cursor: not-allowed !important;
      |  filter: grayscale(0.5);
      |  border-color: transparent !important;
      |}
      |
      |.lobby-btn:not(:disabled):hover {
      |  transform: translateY(-2px);
      |  cursor: pointer;
      |}*/
      |.pixel-btn {
      |  min-width: 200px;
      |  padding: 0.85rem 1.5rem;
      |  border-radius: 999px;
      |  border: none;
      |  font-size: 0.9rem;
      |  letter-spacing: 0.08em;
      |  font-weight: 700;
      |  box-shadow: 0 10px 20px rgba(0,0,0,0.35);
      |  transition: transform 0.15s ease, filter 0.15s ease;
      |  cursor: pointer;
      |}
      |.action-btn {
      |  min-width: 200px;
      |  padding: 0.85rem 1.5rem;
      |  border-radius: 999px;
      |  border: none;
      |  font-size: 0.9rem;
      |  letter-spacing: 0.08em;
      |  font-weight: 700;
      |  box-shadow: 0 10px 20px rgba(0,0,0,0.35);
      |  transition: transform 0.15s ease, filter 0.15s ease;
      |  translate: 0% -16%;
      |}/*
      |.action-btn:disabled {
      |  background: #6b7280 !important;
      |  color: rgba(255,255,255,0.7) !important;
      |  cursor: not-allowed !important;
      |  filter: grayscale(0.5);
      |  border-color: transparent !important;
      |}
      |
      |.action-btn:not(:disabled):hover {
      |  transform: translateY(-2px);
      |  cursor: pointer;
      |}
      |
      |.pixel-btn:disabled {
      |  background: #6b7280;
      |  color: rgba(255,255,255,0.7);
      |  cursor: not-allowed;
      |  filter: grayscale(0.5);
      |}
      |
      |.pixel-btn:not(:disabled):hover {
      |  transform: translateY(-2px);
      |}*/
      |
      |.overlay {
      |  position: fixed;
      |  inset: 0;
      |  background: rgba(4,5,12,0.78);
      |  display: flex;
      |  flex-direction: column;
      |  gap: 1rem;
      |  justify-content: center;
      |  align-items: center;
      |  z-index: 30;
      |  text-align: center;
      |  padding: 2rem;
      |}
      |
      |.overlay-panel {
      |  background: rgba(22,26,52,0.92);
      |  padding: 2rem;
      |  border-radius: 24px;
      |  box-shadow: 0 12px 30px rgba(0,0,0,0.45);
      |  max-width: 520px;
      |}
      |.new-round-banner {
      |  position: absolute;
      |  top: 50%;
      |  left: 50%;
      |
      |  background: #e45761;
      |  padding: 2rem;
      |  border-radius: 24px;
      |  width: fit-content;
      |  max-width: 90%;
      |
      |  animation: round-start-banner-move 1.5s ease-in forwards;
      |  z-index: 10;
      |}
      |.current-round-banner {
      |  position: absolute;
      |  top: 50%;
      |  left: 50%;
      |
      |  background: #e45761;
      |  padding: 2rem;
      |  border-radius: 24px;
      |  width: fit-content;
      |  max-width: 90%;
      |  transform: translate(-20%, -380%) scale(0.45);
      |  opacity:1;
      |
      |  z-index: 10;
      |}
      |.win-box {
      |  background: #2c815b;
      |  padding: 0 2rem;
      |  border-radius: 24px;
      |  position: absolute;
      |  translate: 0 200%;
      |  max-height: 50px;
      |  animation: round-end-box-pop 1.5s ease-in forwards;
      |  z-index:10;
      |}
      |.round-end-box-text{
      |  color: white;
      |  translate: 0px -5px
      |}
      |.eliminated-box {
      |  background: #a12626;
      |  padding: 0 2rem;
      |  border-radius: 24px;
      |  position: absolute;
      |  translate: 0 200%;
      |  max-height: 50px;
      |  animation: round-end-box-pop 1.5s ease-in forwards;
      |  z-index:10;
      |}
      |
      |.ready-list {
      |  margin-top: 1.5rem;
      |  display: flex;
      |  flex-direction: column;
      |  gap: 0.75rem;
      |}
      |
      |.ready-entry {
      |  display: flex;
      |  justify-content: space-between;
      |  align-items: center;
      |  background: rgba(9,12,24,0.55);
      |  padding: 0.75rem 1rem;
      |  border-radius: 14px;
      |  font-size: 0.85rem;
      |}
      |
      |.ready-pill {
      |  border-radius: 999px;
      |  padding: 0.3rem 0.9rem;
      |  font-size: 0.75rem;
      |  letter-spacing: 0.08em;
      |}
      |
      |.ready-pill.ready {
      |  background: rgba(52,211,153,0.2);
      |  color: #6ee7b7;
      |}
      |
      |.ready-pill.waiting {
      |  background: rgba(248,113,113,0.2);
      |  color: #fca5a5;
      |}
      |
      |.bet-input {
      |  background: rgba(15,18,28,0.7);
      |  border: 2px solid rgba(255,255,255,0.15);
      |  border-radius: 14px;
      |  padding: 0.85rem;
      |  color: white;
      |  width: 140px;
      |  text-align: center;
      |  font-size: 1rem;
      |}
      |
      |.card-placeholder {
      |  width: 140px;
      |  height: 200px;
      |  border-radius: 16px;
      |  border: 3px dashed rgba(255,255,255,0.25);
      |  display: flex;
      |  align-items: center;
      |  justify-content: center;
      |  font-size: 0.85rem;
      |  color: rgba(255,255,255,0.7);
      |}
      |
      |.mayhem-glow {
      |  box-shadow: 0 0 18px rgba(255, 215, 69, 0.9);
      |}
      |""".stripMargin)
  )

  /** Converts a card value into the identifier used by the asset filenames. */
  private def valueId(value: Values): String =
    require(value != null, "Card value must not be null")
    val id = value match
      case Values.Ace            => "A"
      case Values.King           => "K"
      case Values.Queen          => "Q"
      case Values.Jack           => "J"
      case Values.Number(number) => number.toString
    id.ensuring(_.nonEmpty, "Card value identifier cannot be empty")

  /** Produces the lowercase identifier for a suit. */
  private def suitId(suit: Suit): String =
    require(suit != null, "Suit must not be null")
    val id = suit.toString.toLowerCase
    id.ensuring(_.nonEmpty, "Suit identifier cannot be empty")

  /** Returns the public path for the sprite corresponding to a card. */
  private def cardAsset(card: Cards): String =
    require(card != null, "Card cannot be null")
    val path = card.typeCard match
      case CardType.Normal => s"/static/cards/${suitId(card.suit)}_${valueId(card.value)}.png"
      case other           => mayhemAssets.getOrElse(other, s"/static/cards/${suitId(card.suit)}_${valueId(card.value)}.png")
    path.ensuring(_.nonEmpty, "Card asset path must not be empty")

  /** Provides the textual description for a special Mayhem card type. */
  private def mayhemDescription(cardType: CardType): String =
    require(cardType != null, "Card type must not be null")
    val description = cardType match
      case CardType.WildAce =>
        "WILD ACE — choose any value 5 to 11"
      case CardType.Vanguard =>
        "VANGUARD — immune if you win"
      case CardType.Saboteur =>
        "SABOTEUR — forces stand and pick a target"
      case _ => ""
    description.ensuring(_ != null, "Description cannot be null")

  /** Finds the first Mayhem card in a hand and pairs it with its description. */
  private def mayhemInfo(hand: Hand): Option[(CardType, String)] =
    require(hand != null, "Hand must not be null")
    val info = hand.find(_.typeCard != CardType.Normal).map(card => (card.typeCard, mayhemDescription(card.typeCard)))
    info.ensuring(_.forall(_._2 != null), "Mayhem info must always contain a description")

  /** Renders a single card sprite with offsets and optional face-down behaviour. */
  private def renderCard(card: Cards, index: Int, hideFace: Boolean): Frag =
    require(card != null, "Card cannot be null")
    require(index >= 0, "Card index cannot be negative")
    val offsetX = index * 28
    val offsetY = index * 8
    val cardSrc = if hideFace then "/static/cards/card_back.png" else cardAsset(card)
    val cardClass =
      if hideFace then "card-sprite"
      else if card.typeCard == CardType.Normal then "card-sprite"
      else "card-sprite mayhem-glow"
    img(
      src := cardSrc,
      cls := cardClass,
      style := s"top:${offsetY}px;left:${offsetX}px;opacity:${0.95 - index * 0.05};z-index:${index + 1};"
    ).ensuring(_ != null, "renderCard must always return a fragment")

  /** Builds the DOM fragment that represents an entire hand. */
  private def renderHand(hand: Hand, hideFirstCard: Boolean = false): Frag =
    require(hand != null, "Hand must not be null")
    val fragment =
      if hand.isEmpty then
        div(cls := "card-placeholder", "Awaiting cards…")
      else
        div(
          cls := "card-stack",
          frag(hand.zipWithIndex.map { case (card, idx) =>
            renderCard(card, idx, hideFirstCard && idx == 0)
          })
        )
    fragment.ensuring(_ != null, "renderHand must always return a fragment")

  /** Renders an abstract deck stack that hints at the number of remaining cards. */
  private def renderDeckStack(remaining: Int): Frag =
    require(remaining >= 0, "Remaining deck size cannot be negative")
    val visible = math.min(5, math.max(1, remaining / 5 + 1))
    div(
      cls := "deck-stack",
      frag((0 until visible).map { idx =>
        val offset = idx * 6
        img(
          src := "/static/cards/card_back.png",
          style := s"transform: translate(${offset}px, -${offset}px); opacity:${0.7 + idx * 0.05}; z-index:$idx;"
        )
      })
    ).ensuring(_ != null, "Deck stack fragment cannot be null")

  private val maxDisplayedHearts = 10
  private val hpPerHeartSegment  = 4

  /** Chooses the appropriate heart sprite path for a HP segment value. */
  private def heartSpriteFor(segmentHp: Int): String =
    require(segmentHp >= 0, "Segment HP cannot be negative")
    val sprite = segmentHp match
      case hp if hp >= 4 => "/static/ui/heart_3.png"
      case 3             => "/static/ui/heart_2.png"
      case 2             => "/static/ui/heart_1.png"
      case _             => "/static/ui/heart_0.png"
    sprite.ensuring(_.nonEmpty, "Sprite path cannot be empty")

  /** Builds the sequence of heart sprites visualising a player's HP. */
  private def heartStrip(hp: Int): Frag =
    require(hp >= 0, "HP cannot be negative")
    val positiveHp = math.max(0, hp)
    val heartCount =
      if positiveHp == 0 then 0
      else math.min(maxDisplayedHearts, (positiveHp + hpPerHeartSegment - 1) / hpPerHeartSegment)
    val strip = div(
      cls := "heart-strip",
      frag(
        (0 until heartCount).map { idx =>
          val segmentHp = math.min(
            hpPerHeartSegment,
            math.max(0, positiveHp - idx * hpPerHeartSegment)
          )
          img(
            cls := "heart-sprite",
            src := heartSpriteFor(segmentHp),
            alt := "Heart"
          )
        }
      )
    )
    strip.ensuring(_ != null, "heartStrip must return a fragment")

  /** Generates the transient status badge (bust / blackjack) for a player. */
  private def statusBadge(player: Player): Frag =
    require(player != null, "Player must not be null")
    val blackjack = player.currentHand.length == 2 && player.totalPlayerHandScore == 21
    val badge = (player.lastRoundResult, blackjack) match
      case (Some(RoundResult.Bust), _) =>
        div(
          cls := "status-badge",
          img(cls := "badge-img", src := "/static/ui/bust.png", alt := "BUST")
        )
      case (_, true) =>
        div(
          cls := "status-badge",
          img(cls := "badge-img", src := "/static/ui/blackjack.png", alt := "BLACKJACK")
        )
      case _ => frag()
    badge.ensuring(_ != null, "statusBadge must always return a fragment")

  private val playerColors = List("#78dcca", "#f8b4b4", "#facc5f", "#a5b4fc", "#f472b6", "#6ee7b7")
  private var homeRedirectScheduled = false

  /** Picks the player with the highest HP (alive first, otherwise by remaining HP). */
  private def determineWinner(players: List[Player]): Option[Player] =
    require(players != null, "Players collection must not be null")
    require(players.nonEmpty, "There must be at least one player to determine a winner")
    val alive = players.filter(_.hp > 0)
    val result =
      if alive.nonEmpty then Some(alive.maxBy(_.hp))
      else players.sortBy(p => -p.hp).headOption
    result.ensuring(_.nonEmpty, "A winner must exist when at least one player is provided")

  private val confettiImgClass = "victory-confetti-frame"
  private val confettiFrameCount = 181
  private val confettiFrameDelayMs = 45.0
  private var confettiFrame = 0
  private var confettiIntervalHandle: Option[SetIntervalHandle] = None

  /** Computes the sprite path for the requested confetti animation frame. */
  private def confettiFramePath(frame: Int): String =
    require(confettiFrameCount > 0, "There must be at least one confetti frame")
    val safeIndex = ((frame % confettiFrameCount) + confettiFrameCount) % confettiFrameCount
    f"/static/confetti/$safeIndex%04d.png"
      .ensuring(_.nonEmpty, "Confetti frame path cannot be empty")

  /** Propagates the current confetti frame to every animated image. */
  private def applyConfettiFrame(): Unit =
    val frames = dom.document.querySelectorAll(s".$confettiImgClass")
    var idx = 0
    while idx < frames.length do
      frames.item(idx) match
        case img: html.Image => img.src = confettiFramePath(confettiFrame)
        case _ => ()
      idx += 1
    ()
      .ensuring(_ => confettiFrame >= 0, "Confetti frame index remains non-negative")

  /** Starts the confetti animation interval if it is not already running. */
  private def startConfettiAnimation(): Unit =
    require(confettiFrameCount > 0, "Confetti frames must be positive")
    if confettiIntervalHandle.isEmpty then
      confettiFrame = 0
      applyConfettiFrame()
      val handle = setInterval(confettiFrameDelayMs) {
        confettiFrame = (confettiFrame + 1) % confettiFrameCount
        applyConfettiFrame()
      }
      confettiIntervalHandle = Some(handle)
    ()
      .ensuring(_ => confettiFrame >= 0, "Confetti frame remains valid after starting")

  /** Cancels the confetti animation interval and resets the frame counter. */
  private def stopConfettiAnimation(): Unit =
    confettiIntervalHandle.foreach(clearInterval)
    confettiIntervalHandle = None
    confettiFrame = 0
    applyConfettiFrame()
    ()
      .ensuring(_ => confettiFrame == 0, "Confetti frame resets to 0 after stopping")

  /** Ensures the confetti animation state matches the celebration flag. */
  private def updateConfettiAnimation(active: Boolean): Unit =
    if active then startConfettiAnimation()
    else if confettiIntervalHandle.nonEmpty then stopConfettiAnimation()

  /** Queues a delayed redirect to the lobby unless one has already been scheduled. */
  private def scheduleHomeRedirect(delayMs: Int = 750): Unit =
    require(delayMs >= 0, "Delay must be non-negative")
    if !homeRedirectScheduled then
      homeRedirectScheduled = true
      setTimeout(delayMs) {
        dom.window.location.href = "/"
      }
    ()
      .ensuring(_ => homeRedirectScheduled || delayMs >= 0, "Redirect flag is consistent after scheduling")

  /** Builds the UI panel describing a player slot. */
  private def renderPlayerPanel(player: Player, isYou: Boolean, isActive: Boolean, color: String = "#78dcca", view: View): Frag =
    require(player != null, "Player cannot be null")
    require(color != null && color.nonEmpty, "Color must be a valid CSS string")
    require(view != null, "View cannot be null")
    val title = if isYou then "You" else player.userId
    val glow = if isActive then "0 0 24px rgba(72, 223, 255, 0.6)" else "none"
    val eliminated = player.hp <= 0
    val frameClass = if eliminated then "player-frame eliminated" else "player-frame"
    div(
      cls := frameClass,
      if eliminated then () else style := s"filter:${if player.isSabotaged then "grayscale(0.6)" else "none"};",
      div(cls := "hp-label", s"HEALTH : ${player.hp}"),
      heartStrip(player.hp),
      div(
        cls := "hand-window",
        style := s"box-shadow:$glow;",
        mayhemInfo(player.currentHand).map { case (_, desc) => div(cls := "mayhem-chip", desc)
        }.getOrElse(frag()),
        renderHand(player.currentHand),
        statusBadge(player),
        roundEndEffects(view,player)
      ),
      div(cls := "player-name", title),
      div(
        cls := "bet-board",
        div(cls := "bet-entry", span("Bet"), span(player.betAmountHp.toString)),
        div(cls := "bet-entry", span("Score"), span(player.totalPlayerHandScore.toString)),
        div(cls := "bet-entry", span("Action"), span(player.playerAction.map(_.toString).getOrElse("…")))
      )
    ).ensuring(_ != null, "Player panel fragment cannot be null")

  /** Optional overlay prompting the user to place their bet. */
  private def bettingOverlay(view: View, canBet: Boolean): Frag =
    require(view != null, "View cannot be null")
    val me = view.yourPlayerView
    val fragment =
      if view.currentPhase == GamePhase.Betting && canBet then
        val maxBet = math.max(1, me.hp - 1)
        val inputId = s"bet-input-${me.userId}"
        val placeBet = () =>
          val raw = Option(dom.document.getElementById(inputId)).collect { case el: html.Input => el.value }
          val amount = raw.flatMap(v => Option(v.toIntOption).flatten).getOrElse(maxBet)
          val clamped = amount.max(1).min(maxBet)
          sendEvent(Event.PlaceBet(true, clamped))
        div(
          cls := "overlay",
          div(
            cls := "overlay-panel",
            h2("Place your bet"),
            p("You must keep at least 1 HP."),
            input(
              cls := "bet-input",
              tpe := "number",
              id := inputId,
              min := "1",
              max := maxBet.toString,
              value := maxBet.toString
            ),
            button(
              cls := "pixel-btn",
              style := "background:url(/static/ui/buttons/blueButton.png) no-repeat; background-size: cover; image-rendering: pixelated; margin-left:1rem;",
              onclick := { () => placeBet() },
              "Lock bet"
            )
          )
        )
      else frag()
    fragment.ensuring(_ != null, "Betting overlay fragment cannot be null")

  /** Overlay for the Saboteur hit targeting phase. */
  private def targetingOverlay(view: View, canTarget: Boolean): Frag =
    require(view != null, "View cannot be null")
    val fragment =
      if view.currentPhase == GamePhase.Targeting && view.isYourTurn && canTarget then
        val alive = view.opponentView.filter(_.hp > 0)
        if alive.isEmpty then frag()
        else
          div(
            cls := "overlay",
            div(
              cls := "overlay-panel",
              h2("Choose a rival to snipe"),
              p("Each target costs the bet HP if you win."),
              frag(alive.map { opp =>
                button(
                  cls := "pixel-btn",
                  style := "background:url(/static/ui/buttons/blueButton.png) no-repeat; background-size: cover; image-rendering: pixelated; margin-left:1rem;margin-bottom:0.5rem;",
                  onclick := { () => sendEvent(Event.Attack(opp)) },
                  s"${opp.userId} — HP ${opp.hp}"
                )
              })
            )
          )
      else frag()
    fragment.ensuring(_ != null, "Targeting overlay fragment cannot be null")

  /** Overlay allowing a Saboteur card holder to pick their victim. */
  private def saboteurOverlay(view: View, canSaboteur: Boolean): Frag =
    require(view != null, "View cannot be null")
    val fragment =
      if view.currentPhase == GamePhase.SaboteurTargeting && canSaboteur then
        val options = view.opponentView.filter(p => p.hp > 0 && !p.playerAction.contains(PlayerAction.Stand) && p.totalPlayerHandScore < 21)
        val content =
          if options.isEmpty then
            frag(
              p("No valid targets remain. Waiting for the round to continue…")
            )
          else
            frag(options.map { opp =>
              button(
                cls := "pixel-btn",
                style := "background:url(/static/ui/buttons/redButton.png) no-repeat; background-size: cover; image-rendering: pixelated;margin-bottom:0.5rem;",
                onclick := { () => sendEvent(Event.SaboteurTargetChosen(opp.userId)) },
                s"${opp.userId} (${opp.totalPlayerHandScore})"
              )
            })

        div(
          cls := "overlay",
          div(
            cls := "overlay-panel",
            h2("Saboteur Mayhem"),
            if options.isEmpty then
              p("No players can be sabotaged right now.")
            else
              p("Pick a player to sabotage before they stand."),
            content
          )
        )
      else frag()
    fragment.ensuring(_ != null, "Saboteur overlay fragment cannot be null")

  /** Creates the animated banner that introduces a new round. */
  private def newRoundBanner(view: View, roundResolved: Boolean): Frag =
    require(view != null, "View cannot be null")
    val fragment = view.roundSummary match
      case Some(summary) if roundResolved && view.currentPhase == GamePhase.Betting && !summary.acknowledged =>
        div(
            cls := "new-round-banner",
            h1(s"Round ${summary.roundNumber + 1}")
        )
      case _ => frag()
    fragment.ensuring(_ != null, "New round banner fragment cannot be null")

  /** Shows the sticky banner indicating which round is currently underway. */
  private def currentRoundBanner(view: View): Frag =
    require(view != null, "View cannot be null")
    val fragment = view.roundSummary match
      case Some(summary) =>
        if (view.currentPhase == GamePhase.Betting && !summary.acknowledged) || ((view.currentPhase == GamePhase.Betting && (view.yourPlayerView.hp == 20 && view.opponentView.forall(p => p.hp == 20))))
        then
          frag()
        else div(
            cls := "current-round-banner",
            h1(s"Round ${view.roundNumber}")
        )
      case _ => div(
            cls := "current-round-banner",
            h1(s"Round ${view.roundNumber}")
        )
    fragment.ensuring(_ != null, "Current round banner fragment cannot be null")

  /** Renders transient effects like WIN/ELIMINATED badges after a round. */
  private def roundEndEffects(view: View, player: Player): Frag =
    require(view != null, "View cannot be null")
    require(player != null, "Player cannot be null")
    val fragment = view.roundSummary match
      case Some(summary) if view.currentPhase != GamePhase.Betting =>
        val relevantRound =
          summary.roundNumber == view.roundNumber ||
            (view.currentPhase == GamePhase.Betting && view.roundNumber == summary.roundNumber + 1)
        if !summary.acknowledged && relevantRound then
          if summary.winners.contains(player.userId) then
            div(
              cls := "win-box",
              h2(cls := "round-end-box-text", "WIN")
            )
          else if summary.eliminated.contains(player.userId) then
            div(
              cls := "eliminated-box",
              h2(cls := "round-end-box-text", "ELIMINATED")
            )
          else frag()
        else frag()
      case _ => frag()
    fragment.ensuring(_ != null, "Round end effects fragment cannot be null")

  /** Builds the celebratory panel in the Game Over overlay when you win. */
  private def victoryPanel(view: View, winnerOpt: Option[Player]): Frag =
    require(view != null, "View cannot be null")
    val youWon =
      view.currentPhase == GamePhase.GameOver && winnerOpt.exists(_.userId == view.yourPlayerView.userId)
    val fragment =
      if youWon then
        val hpLine = s"HP Remaining: ${view.yourPlayerView.hp}"
        div(
          cls := "victory-panel",
          div(
            cls := "victory-panel__content",
            span(cls := "victory-panel__eyebrow", "Blackjack Mayhem"),
            span(cls := "victory-panel__title", "YOU WIN!"),
            span(cls := "victory-panel__stat", "Mayhem Champion"),
            span(cls := "victory-panel__stat", hpLine),
            span(cls := "victory-panel__note", "Lock in a rematch or bask in the glory.")
          )
        )
      else frag()
    fragment.ensuring(_ != null, "Victory panel fragment cannot be null")

  /** Displays floating confetti sprites when the local player wins the match. */
  private def victoryAtmosphere(view: View, winnerOpt: Option[Player]): Frag =
    require(view != null, "View cannot be null")
    val youWon =
      view.currentPhase == GamePhase.GameOver && winnerOpt.exists(_.userId == view.yourPlayerView.userId)
    val fragment =
      if youWon then
        div(
          cls := "victory-atmosphere",
          img(
            cls := s"victory-popper $confettiImgClass",
            src := confettiFramePath(0),
            alt := "Celebration confetti"
          )
        )
      else frag()
    fragment.ensuring(_ != null, "Victory atmosphere fragment cannot be null")

  /** Displays decisions and rematch controls once the match has ended. */
  private def gameOverOverlay(view: View, players: List[Player], winnerOpt: Option[Player]): Frag =
    require(view != null, "View cannot be null")
    require(players != null, "Players list cannot be null")
    val fragment =
      if view.currentPhase == GamePhase.GameOver then
        val me = view.yourPlayerView
        val winnerMessage = winnerOpt match
          case Some(p) if p.userId == me.userId && p.hp > 0 =>
            "You survive the mayhem!"
          case Some(p) if p.userId == me.userId =>
            "You win by last strike!"
          case Some(p) if p.hp > 0 =>
            s"${p.userId} stands victorious!"
          case Some(p) =>
            s"${p.userId} wins by elimination!"
          case None =>
            "No one survives this round."
        val decisionOpt = me.rematchDecision
        val waitingDecisions = players.count(_.rematchDecision.isEmpty)
        val rematchers = players.count(_.rematchDecision.contains(true))
        val insufficientPlayers = waitingDecisions == 0 && rematchers < 2
        if insufficientPlayers && decisionOpt.contains(true) then
          scheduleHomeRedirect(1800)
        val statusLabel =
          if insufficientPlayers then "Need at least 2 players for a rematch. Returning to lobby..."
          else if waitingDecisions == 0 then "All players have decided."
          else s"Waiting on $waitingDecisions decision(s)…"
        val decisionLabel = decisionOpt match
          case Some(true)  => "Rematch locked"
          case Some(false) => "You chose to quit"
          case None => "Pick your fate"

        def decisionPill(p: Player): Frag =
          val label = if p.userId == me.userId then "You" else p.userId
          val (pillCls, pillText) = p.rematchDecision match
            case Some(true)  => ("ready", "REMATCH")
            case Some(false) => ("waiting", "QUIT")
            case None  => ("waiting", "PENDING")
          div(
            cls := "ready-entry",
            span(label),
            span(cls := s"ready-pill $pillCls", pillText)
          )

        div(
          cls := "overlay",
          div(
            cls := "overlay-panel game-over-panel",
            victoryPanel(view, winnerOpt),
            h2("Game Over"),
            p(winnerMessage),
            p(decisionLabel),
            p(statusLabel),
            div(cls := "ready-list", frag(players.map(decisionPill))),
            div(
              style := "display:flex;gap:0.5rem;margin-top:1rem;",
              button(
                cls := "pixel-btn",
                style := s"background:url(/static/ui/buttons/${if (decisionOpt.contains(true)) then "grayButton.png" else "blueButton.png"}) no-repeat; background-size: cover; image-rendering: pixelated;flex:1;",
                if (decisionOpt.contains(true)) disabled else (),
                onclick := { () => if decisionOpt.isEmpty then sendEvent(Event.GameOverDecision(true)) },
                if decisionOpt.contains(true) then "Rematch ready" else "Rematch"
              ),
              button(
                cls := "pixel-btn",
                style := s"background:url(/static/ui/buttons/${if (decisionOpt.contains(false)) then "grayButton.png" else "redButton.png"}) no-repeat; background-size: cover; image-rendering: pixelated;flex:1;",
                if (decisionOpt.contains(false)) disabled else (),
                onclick := { () =>
                  if decisionOpt.isEmpty then
                    sendEvent(Event.GameOverDecision(false))
                  scheduleHomeRedirect()
                },
                if decisionOpt.contains(false) then "Quitting" else "Quit"
              )
            ),
            p(cls := "action-note", style := "margin-top:0.75rem;", "Choose to continue or leave the table.")
          )
        )
      else frag()
    fragment.ensuring(_ != null, "Game over overlay fragment cannot be null")

  /** Overlay that coordinates the lobby ready-up flow before the match. */
  private def lobbyOverlay(view: View): Frag =
    require(view != null, "View cannot be null")
    val fragment =
      if view.currentPhase == GamePhase.Start then
        val me = view.yourPlayerView
        val players = me +: view.opponentView
        val readyCount = players.count(_.isReady)
        val totalPlayers = players.length.max(1)
        val buttonDisabled = me.isReady
        val statusLabel =
          if readyCount == totalPlayers then "All players ready!"
          else s"$readyCount / $totalPlayers players ready"
        val buttonLabel = if buttonDisabled then "Ready!" else "Ready up"
        val hintText =
          if buttonDisabled then "Waiting for everyone else to lock in…"
          else "Signal you're ready to begin Mayhem."
        div(
          cls := "overlay",
          div(
            cls := "overlay-panel",
            div(
              cls := "lobby-logo",
              style := "text-align: center; margin-bottom: 1.5rem;",
              img(
                src := "/static/ul2025app11-transparentbg.png",
                alt := "Blackjack Mayhem",
                style := "max-width: 200px; width: 100%; height: auto; image-rendering: pixelated;"
              )
            ),
            h2("Choose your seat"),
            p(statusLabel),
            div(
              cls := "ready-list",
              frag(players.map { player =>
                val label = if player.userId == me.userId then "You" else player.userId
                val readyCls = if player.isReady then "ready" else "waiting"
                val readyText = if player.isReady then "READY" else "WAITING"
                div(
                  cls := "ready-entry",
                  span(label),
                  span(cls := s"ready-pill $readyCls", readyText)
                )
              })
            ),
            button(
              cls := "pixel-btn",
              style := s"background:url(/static/ui/buttons/${if buttonDisabled then "grayButton.png" else "blueButton.png"}) no-repeat; background-size: cover; image-rendering: pixelated;color:#041016;margin-top:1rem;",
              if (buttonDisabled) disabled else (),
              onclick := { () => if !buttonDisabled then sendEvent(Event.PlaceBet(false, 0)) },
              buttonLabel
            ),
            p(cls := "action-note", style := "margin-top:0.75rem;", hintText)
          )
        )
      else frag()
    fragment.ensuring(_ != null, "Lobby overlay fragment cannot be null")

  /** Main render method invoked by the websocket harness each time the state changes. */
  override def render(userId: UserId, view: View): Frag =
    require(userId != null, "userId cannot be null")
    require(view != null, "View cannot be null")
    val me        = view.yourPlayerView
    val dealer    = view.dealerView
    val opponents = view.opponentView

    val dealingTurn     = view.currentPhase == GamePhase.Dealing && view.isYourTurn
    val canBet          = view.possibleActions.contains(ActionTag.CanBet)
    val canTarget       = view.possibleActions.contains(ActionTag.CanTarget)
    val canSaboteur     = view.possibleActions.contains(ActionTag.CanChooseSaboteurTarget)
    val hasSaboteurCard = me.currentHand.exists(_.typeCard == CardType.Saboteur)
    val canHit          = dealingTurn && me.totalPlayerHandScore < 21 && me.hp > 0 && !hasSaboteurCard
    val canStand        = dealingTurn && !me.isSabotaged
    val allPlayers      = me +: opponents
    val roundResolved   = view.currentPhase != GamePhase.Dealing
    val pendingRoundSummary = view.roundSummary.filter(summary => !summary.acknowledged)
    val dealerHandFromSummary = pendingRoundSummary.map(_.dealerHand)
    val dealerScoreFromSummary = pendingRoundSummary.map(_.dealerScore)
    val dealerBustedFromSummary = pendingRoundSummary.map(_.dealerBusted)
    val dealerHandRevealed =
      pendingRoundSummary.nonEmpty || (view.roundSummary.nonEmpty && roundResolved) || view.currentPhase == GamePhase.GameOver
    val hideDealerHoleCard = pendingRoundSummary.isEmpty && dealer.currentHand.nonEmpty && !dealerHandRevealed
    val dealerHandForDisplay = dealerHandFromSummary.getOrElse(dealer.currentHand)
    val dealerScoreText =
      if dealerHandForDisplay.isEmpty then "—"
      else dealerScoreFromSummary.map(_.toString).getOrElse {
        if hideDealerHoleCard then "??"
        else dealer.totalDealerHandScrore.toString
      }
    val dealerStatusText = if dealerBustedFromSummary.getOrElse(dealer.dealerIsBusted) then "BUSTED" else "Active"
    
    if roundResolved && view.roundSummary.exists(summary => !summary.acknowledged) && view.currentPhase == GamePhase.Betting then
      setTimeout(1500){
      sendEvent(Event.AcknowledgeNextRound)}


    val winnerOpt = determineWinner(allPlayers)
    val celebratingWin = view.currentPhase == GamePhase.GameOver && winnerOpt.exists(_.userId == me.userId)
    updateConfettiAnimation(celebratingWin)
    if view.currentPhase != GamePhase.GameOver && homeRedirectScheduled then
      homeRedirectScheduled = false
    val playersWithColor = allPlayers.zipWithIndex.map { case (player, idx) =>
      val tint = playerColors(idx % playerColors.length)
      val active = dealingTurn && idx == 0
      (player, idx == 0, active, tint)
    }
    val actionNote =
      if view.currentPhase != GamePhase.Dealing then "Actions unlock once dealing begins."
      else if !view.isYourTurn then "Waiting for the other players to finish…"
      else if me.totalPlayerHandScore >= 21 then "Score is 21+, drawing is disabled."
      else if me.isSabotaged then "Saboteur effect: you must hit."
      else if hasSaboteurCard then "Would be too broken if you could hit as the Saboteur, right?"
      else ""

    val rootClasses =
      if me.hp <= 0 && view.currentPhase != GamePhase.GameOver then "pixel-root eliminated-view"
      else "pixel-root"

    div(
      styles,
      cls := rootClasses,
      div(newRoundBanner(view, roundResolved)),
      div(currentRoundBanner(view)),
      div(
        cls := "table-shell",
        div(
          cls := "round-pill",
          span(view.currentPhase.toString)
        ),
        div(
          cls := "dealer-stage",
          div(cls := "dealer-hand", renderHand(dealerHandForDisplay, hideDealerHoleCard)),
          div(
            cls := "dealer-banner",
            div(cls := "banner-title", "Blackjack Mayhem"),
            div(
              cls := "banner-stats",
              span(s"Dealer must draw to 16 and stand on all 17's")
            )
          ),
          renderDeckStack(dealer.masterDeck.size)
        ),

        div(
          cls := "message-bar",
          if actionNote.nonEmpty then
            div(cls := "action-note", actionNote)
          else frag()
        ),

        div(
          cls := "action-bar",
          div(
            cls := "actions-panel",
            h3(if dealingTurn then "YOUR TURN" else "Actions"),
            div(
              button(
                cls := "action-btn",
                style := s"background:url(/static/ui/buttons/${if !canHit then "grayButton.png" else "blueButton.png"}) no-repeat; background-size: cover; image-rendering: pixelated;color:#02121d;",
                if (!canHit) disabled else (),
                onclick := { () =>
                  if canHit then
                    sendEvent(Event.Hit(true))
                },
                "HIT"
              ),
              button(
                cls := "action-btn",
                style := "background:url(/static/ui/buttons/redButton.png) no-repeat; background-size: cover; image-rendering: pixelated;color:#2c0a0a;margin-left:1rem;",
                onclick := { () =>
                  if canStand then
                    sendEvent(Event.Stand(true))
                },
                "STAND"
              )
            )
          )
        ),
        div(
          cls := "bets-row",
          div(
            cls := "bets-strip",
            h4("Everyone's bets"),
            div(
              cls := "bets-table",
              frag(playersWithColor.map { case (player, isYou, _, tint) =>
                div(
                  cls := "bet-row",
                  div(
                    cls := "bet-player",
                    span(cls := "bet-chip", style := s"background:$tint;"),
                    span(if isYou then "You" else player.userId),
                    if isYou then span(cls := "bet-you-tag", "YOU") else frag()
                  ),
                  span(cls := "bet-amount", s"${player.betAmountHp} HP")
                )
              })
            )
          ),
          div(
            cls := "dealer-info-card",
            h4("Dealer intel"),
            div(
              cls := "dealer-stat",
              span("Score"),
              span(dealerScoreText)
            ),
            div(
              cls := "dealer-stat",
              span("Deck"),
              span(s"${dealer.masterDeck.size} cards")
            ),
            div(
              cls := "dealer-stat",
              span("Status"),
              span(dealerStatusText)
            )
          )
        ),
        div(
          cls := "player-grid",
          frag(playersWithColor.map { case (player, isYouFlag, active, tint) =>
            renderPlayerPanel(player, isYou = isYouFlag, isActive = active, tint, view)
          })
        ),
        bettingOverlay(view, canBet),
        targetingOverlay(view, canTarget),
        saboteurOverlay(view, canSaboteur),
        gameOverOverlay(view, allPlayers, winnerOpt),
        victoryAtmosphere(view, winnerOpt),
        lobbyOverlay(view)
      ),
      div(
        cls := "pixel-bg",
      )
    ).ensuring(_ != null, "render must return a fragment tree")
