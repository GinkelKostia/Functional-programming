package runner.bots

import runner.*
import scala.util.Random

/**
 * Жадібний бот-збирач монет (поки що на випадковій моделі моторики).
 * Студенти замінюють цю реалізацію на пошук найближчої монети в Лекції 3.
 */
class GreedyBot(seed: Long = 101L) extends CyberBot:
  private val rng = new Random(seed)

  override def name: String = "GreedyBot"

  override def decide(observation: Observation): Action =
    Physics.possibleActions(observation.hero.lane)
        .filter(Physics.isSafeAction(observation, _))
        .maxByOption(getUpcomingScore(observation, _))
        .getOrElse(Action.KeepRunning)
  
  def getUpcomingScore(obs: Observation, action: Action): Int = {
    val (lane, stance) = Physics.next(obs.hero.lane, action)

    obs.upcoming.headOption.map(Physics.gainCoin(_, lane, stance)).getOrElse(0)
  }