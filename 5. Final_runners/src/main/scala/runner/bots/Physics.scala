package runner.bots

import runner.*

object Physics:
    val actionList = List(Action.KeepRunning, Action.MoveLeft, Action.MoveRight, Action.Jump, Action.Duck)
    val laneList = List(Lane.Left, Lane.Right, Lane.Center)

    type SliceScore = Map[Lane, Option[Int]]
    val sliceScore: SliceScore = laneList.map(_ -> Option(0)).toMap

    def possibleActions(lane: Lane): List[Action] =
        actionList.filter{
            case Action.MoveLeft => lane.left.isDefined
            case Action.MoveRight => lane.right.isDefined
            case _ => true
        }

    def next(lane: Lane, action: Action): (Lane, Stance) = {
        action match {
            case Action.MoveLeft => (lane.left.getOrElse(lane), Stance.Running)
            case Action.MoveRight => (lane.right.getOrElse(lane), Stance.Running)
            case Action.Jump => (lane, Stance.Jumping)
            case Action.Duck => (lane, Stance.Ducking)
            case Action.KeepRunning => (lane, Stance.Running)
        }
    }

    def isSurvive(slice: TunnelSlice, lane: Lane, stance: Stance): Boolean = {
        val isLow = slice.hasObstacleAt(lane, Height.Low)
        val isMiddle = slice.hasObstacleAt(lane, Height.Mid)
        val isHigh = slice.hasObstacleAt(lane, Height.High)
        stance match {
            case Stance.Running => !isLow && !isMiddle
            case Stance.Jumping => !isHigh
            case Stance.Ducking => !isLow
        }
    }

    def isSafeAction(obs: Observation, action: Action): Boolean =
        if obs.upcoming.isEmpty then true
        else
            val slice = obs.upcoming.head
            val currentLane = obs.hero.lane

            action match
                case Action.KeepRunning =>
                    isSurvive(slice, currentLane, Stance.Running)
                case Action.MoveLeft =>
                    isSurvive(
                        slice,
                        currentLane.left.getOrElse(currentLane),
                        Stance.Running
                    )
                case Action.MoveRight =>
                    isSurvive(
                        slice,
                        currentLane.right.getOrElse(currentLane),
                        Stance.Running
                    )
                case Action.Jump =>
                    isSurvive(slice, currentLane, Stance.Jumping)
                case Action.Duck =>
                    isSurvive(slice, currentLane, Stance.Ducking)

    def gainCoin(slice: TunnelSlice, lane: Lane, stance: Stance): Int = {
        def coinAtHeight(height: Height) = slice.coinAt(lane, height).getOrElse(0)

        stance match {
            case Stance.Running => coinAtHeight(Height.Low) + coinAtHeight(Height.Mid)
            case Stance.Jumping => coinAtHeight(Height.High)
            case Stance.Ducking => coinAtHeight(Height.Low)
        }
    }

    def traverseSlice(slice: TunnelSlice, generalSliceScore: SliceScore): SliceScore = {
        laneList.map{ lane =>
            lane -> possibleActions(lane).flatMap{ action =>
                val (ln, stance) = next(lane, action)
                if isSurvive(slice, ln, stance) then generalSliceScore(ln).map(_ + gainCoin(slice, ln, stance))
                else None
            }.maxOption  
        }.toMap
    }

    def scoreActions(upcoming: List[TunnelSlice], lane: Lane): List[(Action, Int)] = {
        upcoming match {
            case Nil => Nil
            case head :: tail => {
                val generalSliceScore = tail.foldRight(sliceScore)(traverseSlice)
                possibleActions(lane).flatMap{ action =>
                    val (ln, stance) = next(lane, action)
                    if isSurvive(head, ln, stance) then generalSliceScore(ln).map(coins => (action, coins + gainCoin(head, ln, stance)))
                    else None
                }
            }
        }
    }