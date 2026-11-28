package runner.bots

import runner.*
import scala.util.Random

/**
 * Стратегічний бот із глибоким плануванням траєкторії (поки що на випадковій моделі моторики).
 * Студенти замінюють цю реалізацію на пошук оптимуму графом станів у Лекції 4.
 */
class StrategicBot(seed: Long = 303L) extends CyberBot:
  override def name: String = "StrategicBot"

  override def decide(observation: Observation): Action =
    strategy(observation, chooseDepth(observation.timeBudgetNanos))
            .orElse(strategy(observation, 1))
            .getOrElse(Physics.possibleActions(observation.hero.lane)
                      .find(Physics.isSafeAction(observation, _))
                      .getOrElse(Action.KeepRunning))
  
  def chooseDepth(time: Long): Int = 
    if time >= 1_500_000L then 5
    else if time >= 800_000L then 4
    else if time >= 400_000L then 3
    else if time >= 100_000L then 2
    else 1

  def strategy(obs: Observation, depth: Int): Option[Action] = 
    Physics.scoreActions(obs.upcoming.take(depth), obs.hero.lane).maxByOption{_._2}.map(_._1)