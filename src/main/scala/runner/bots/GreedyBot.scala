
package runner.bots

import runner.*

class GreedyBot(seed: Long = 101L) extends CyberBot:

  override def name: String = "GreedyBot"

  override def decide(observation: Observation): Action =
    val hero = observation.hero

    val candidates = List(
      Action.KeepRunning,
      Action.Jump,
      Action.Duck,
      Action.MoveLeft,
      Action.MoveRight
    )

    val safeActions = candidates.filter(action =>
      isSafe(hero.lane, action, observation.upcoming.headOption)
    )

    safeActions.maxByOption(action =>
      coinValue(hero.lane, action, observation.upcoming)
    ).getOrElse(Action.KeepRunning)

  private def isSafe(
                      lane: Lane,
                      action: Action,
                      nextSlice: Option[TunnelSlice]
                    ): Boolean =
    val (targetLane, stance) = action match
      case Action.MoveLeft =>
        (lane.left.getOrElse(lane), Stance.Running)
      case Action.MoveRight =>
        (lane.right.getOrElse(lane), Stance.Running)
      case Action.Jump =>
        (lane, Stance.Jumping)
      case Action.Duck =>
        (lane, Stance.Ducking)
      case Action.KeepRunning =>
        (lane, Stance.Running)

    nextSlice.forall(slice =>
      val blocked = stance match
        case Stance.Running =>
          slice.hasObstacleAt(targetLane, Height.Low) ||
            slice.hasObstacleAt(targetLane, Height.Mid)
        case Stance.Jumping =>
          slice.hasObstacleAt(targetLane, Height.High)
        case Stance.Ducking =>
          slice.hasObstacleAt(targetLane, Height.Low)

      !blocked
    )

  private def coinValue(
                         lane: Lane,
                         action: Action,
                         slices: List[TunnelSlice]
                       ): Int =
    val (targetLane, stance) = action match
      case Action.MoveLeft =>
        (lane.left.getOrElse(lane), Stance.Running)
      case Action.MoveRight =>
        (lane.right.getOrElse(lane), Stance.Running)
      case Action.Jump =>
        (lane, Stance.Jumping)
      case Action.Duck =>
        (lane, Stance.Ducking)
      case Action.KeepRunning =>
        (lane, Stance.Running)

    slices.take(3).zipWithIndex.map { (slice, index) =>
      val height = stance match
        case Stance.Running => List(Height.Low, Height.Mid)
        case Stance.Jumping => List(Height.High)
        case Stance.Ducking => List(Height.Low)

      val coins = height.map(h =>
        slice.coinAt(targetLane, h).getOrElse(0)
      ).sum

      coins / (index + 1)
    }.sum
