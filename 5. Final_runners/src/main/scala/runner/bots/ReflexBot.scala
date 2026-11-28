package runner.bots

import runner.*
import scala.util.Random

/**
 * Рефлексивний бот (поки що на випадковій моделі моторики).
 * Студенти замінюють цю реалізацію на чисті патерн-матчинги в Лекції 2.
 */
class ReflexBot(seed: Long = 202L) extends CyberBot:
  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    val lane = observation.hero.lane

    if Physics.isSafeAction(observation, Action.KeepRunning) then
        Action.KeepRunning
    else if lane.left.isDefined && Physics.isSafeAction(observation, Action.MoveLeft) then
        Action.MoveLeft
    else if lane.right.isDefined && Physics.isSafeAction(observation, Action.MoveRight) then
        Action.MoveRight
    else if Physics.isSafeAction(observation, Action.Jump) then
        Action.Jump
    else if Physics.isSafeAction(observation, Action.Duck) then
        Action.Duck
    else
        Action.KeepRunning

