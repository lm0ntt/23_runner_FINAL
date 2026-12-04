package runner.bots

import runner.*

class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    observation.upcoming.headOption match
      case None =>
        Action.KeepRunning

      case Some(slice) =>
        val lane = observation.hero.lane

        val candidates = List(
          Action.KeepRunning,
          Action.Duck,
          Action.Jump,
          Action.MoveLeft,
          Action.MoveRight
        )

        candidates.find(action => isSafe(lane, action, slice))
          .getOrElse(Action.KeepRunning)

  private def isSafe(
                      lane: Lane,
                      action: Action,
                      slice: TunnelSlice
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

    stance match
      case Stance.Running =>
        !slice.hasObstacleAt(targetLane, Height.Low) &&
          !slice.hasObstacleAt(targetLane, Height.Mid)

      case Stance.Jumping =>
        !slice.hasObstacleAt(targetLane, Height.High)

      case Stance.Ducking =>
        !slice.hasObstacleAt(targetLane, Height.Low)