
package runner.bots

import runner.*

class StrategicBot(seed: Long = 303L) extends CyberBot:

  override def name: String = "StrategicBot"

  private val actions = List(
    Action.KeepRunning,
    Action.Jump,
    Action.Duck,
    Action.MoveLeft,
    Action.MoveRight
  )

  override def decide(observation: Observation): Action =
    val lane = observation.hero.lane
    val slices = observation.upcoming.take(2)

    if slices.isEmpty then
      Action.KeepRunning
    else if observation.timeBudgetNanos < 2_000_000L then
      fastChoice(lane, slices.head)
    else
      actions
        .flatMap { action =>
          transition(lane, action).flatMap { case (nextLane, nextStance) =>
            if safe(nextLane, nextStance, slices.head) then
              val coins = collectCoins(nextLane, nextStance, slices.head)

              val futureScore = slices.drop(1).headOption match
                case Some(slice) =>
                  actions
                    .flatMap { nextAction =>
                      transition(nextLane, nextAction).map {
                        case (futureLane, futureStance) =>
                          if safe(futureLane, futureStance, slice) then
                            collectCoins(futureLane, futureStance, slice) + 1
                          else
                            -1000
                      }
                    }
                    .maxOption
                    .getOrElse(-1000)

                case None => 0

              Some(action -> (coins + futureScore))
            else
              None
          }
        }
        .maxByOption(_._2)
        .map(_._1)
        .getOrElse(fastChoice(lane, slices.head))

  private def fastChoice(
                          lane: Lane,
                          slice: TunnelSlice
                        ): Action =
    actions
      .flatMap { action =>
        transition(lane, action).filter { case (nextLane, stance) =>
          safe(nextLane, stance, slice)
        }.map { case (nextLane, stance) =>
          action -> collectCoins(nextLane, stance, slice)
        }
      }
      .maxByOption(_._2)
      .map(_._1)
      .getOrElse(Action.KeepRunning)

  private def transition(
                          lane: Lane,
                          action: Action
                        ): Option[(Lane, Stance)] =
    action match
      case Action.MoveLeft =>
        lane.left.map(nextLane => (nextLane, Stance.Running))
      case Action.MoveRight =>
        lane.right.map(nextLane => (nextLane, Stance.Running))
      case Action.Jump =>
        Some((lane, Stance.Jumping))
      case Action.Duck =>
        Some((lane, Stance.Ducking))
      case Action.KeepRunning =>
        Some((lane, Stance.Running))

  private def safe(
                    lane: Lane,
                    stance: Stance,
                    slice: TunnelSlice
                  ): Boolean =
    stance match
      case Stance.Running =>
        !slice.hasObstacleAt(lane, Height.Low) &&
          !slice.hasObstacleAt(lane, Height.Mid)
      case Stance.Jumping =>
        !slice.hasObstacleAt(lane, Height.High)
      case Stance.Ducking =>
        !slice.hasObstacleAt(lane, Height.Low)

  private def collectCoins(
                            lane: Lane,
                            stance: Stance,
                            slice: TunnelSlice
                          ): Int =
    val heights = stance match
      case Stance.Running => List(Height.Low, Height.Mid)
      case Stance.Jumping => List(Height.High)
      case Stance.Ducking => List(Height.Low)

    heights.map(h => slice.coinAt(lane, h).getOrElse(0)).sum
