package runner.bots

import runner.*
import scala.language.future

/**
 * Ансамблевий автопілот, який ухвалює рішення за мажоритарним правилом (Majority Voting).
 *
 * Опитує трьох ботів (GreedyBot, ReflexBot, StrategicBot).
 * Якщо хоча б 2 боти проголосували за одну й ту саму дію — обирається вона.
 * Якщо голоси розділилися порівну (1:1:1) — обирається пріоритетна дія першого бота.
 */
class MajorityBot(greedy: CyberBot, reflex: CyberBot, strategic: CyberBot) extends CyberBot:

  def this(seed: Long = 2026L) = this(
    new GreedyBot(seed + 101L),
    new ReflexBot(seed + 202L),
    new StrategicBot(seed + 303L)
  )

  override def name: String = "MajorityEnsembleBot"

  override def decide(observation: Observation): Action =
    if observation.timeBudgetNanos < 500_000L then
        reflex.decide(observation)
    else 
      val lane = observation.hero.lane
      val votes = List(strategic, reflex, greedy).map(_.decide(observation))

      val safeVotes = votes.filter(Physics.isSafeAction(observation, _))

      val dfs = Physics.scoreActions(observation.upcoming.take(3), lane).map(_._1).toSet
      val safeDecisions =
        val safeDfs = safeVotes.filter(dfs.contains)
        if safeDfs.nonEmpty || dfs.isEmpty then (if safeDfs.nonEmpty then safeDfs else safeVotes)
        else Physics.possibleActions(lane).filter(dfs.contains).take(1)

      val majority = safeDecisions.groupBy(identity).collectFirst { case (a, g) if g.size >= 2 => a }
      majority.orElse(safeDecisions.headOption).getOrElse(
        Physics.possibleActions(lane).find(Physics.isSafeAction(observation, _)).getOrElse(Action.KeepRunning))

  def dfs(obs: Observation, depth: Int): Option[Action] = 
    Physics.scoreActions(obs.upcoming.take(depth), obs.hero.lane).maxByOption{_._2}.map(_._1)