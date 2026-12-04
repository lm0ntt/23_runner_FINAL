package runner.bots

import runner.*

class MajorityBot(val bots: List[CyberBot]) extends CyberBot:

  def this(seed: Long = 2026L) = this(List(
    new GreedyBot(seed + 101L),
    new ReflexBot(seed + 202L),
    new StrategicBot(seed + 303L)
  ))

  override def name: String = "MajorityEnsembleBot"

  private val actionOrder = List(
    Action.Jump,
    Action.Duck,
    Action.MoveLeft,
    Action.MoveRight,
    Action.KeepRunning
  )

  override def decide(observation: Observation): Action =
    if observation.timeBudgetNanos < 500_000L then
      emergencyAction(observation)
    else
      val activeBots =
        if observation.timeBudgetNanos < 2_000_000L then
          bots.filterNot(_.name == "StrategicBot")
        else
          bots

      val votes = activeBots.map { bot =>
        bot.name -> bot.decide(observation)
      }

      val safeVotes = votes.filter { case (_, action) =>
        isSafe(action, observation)
      }

      val majority = actionOrder.find { action =>
        safeVotes.count(_._2 == action) >= 2
      }

      majority.getOrElse {
        val strategic = safeVotes
          .find(_._1 == "StrategicBot")
          .map(_._2)

        val reflex = safeVotes
          .find(_._1 == "ReflexBot")
          .map(_._2)

        strategic
          .orElse(reflex)
          .orElse(safeVotes.headOption.map(_._2))
          .orElse {
            actionOrder.find(action => isSafe(action, observation))
          }
          .getOrElse(Action.KeepRunning)
      }

  private def emergencyAction(observation: Observation): Action =
    observation.upcoming.headOption match
      case None =>
        Action.KeepRunning

      case Some(slice) =>
        val lane = observation.hero.lane

        if isSafeInSlice(Action.KeepRunning, lane, slice) then
          Action.KeepRunning
        else if isSafeInSlice(Action.MoveLeft, lane, slice) then
          Action.MoveLeft
        else if isSafeInSlice(Action.MoveRight, lane, slice) then
          Action.MoveRight
        else if isSafeInSlice(Action.Jump, lane, slice) then
          Action.Jump
        else if isSafeInSlice(Action.Duck, lane, slice) then
          Action.Duck
        else
          Action.KeepRunning

  private def isSafe(
                      action: Action,
                      observation: Observation
                    ): Boolean =
    observation.upcoming.headOption.forall { slice =>
      isSafeInSlice(action, observation.hero.lane, slice)
    }

  private def isSafeInSlice(
                             action: Action,
                             lane: Lane,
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