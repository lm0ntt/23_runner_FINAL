package runner.bots

import runner.*

/**
 * Рефлексивний бот (поки що на випадковій моделі моторики).
 * Студенти замінюють цю реалізацію на чисті патерн-матчинги в Лекції 2.
 */
class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    val hero = observation.hero

    observation.upcoming.headOption match
      case None =>
        Action.KeepRunning

      case Some(slice) =>
        val lane = hero.lane

        val low = slice.hasObstacleAt(lane, Height.Low)
        val mid = slice.hasObstacleAt(lane, Height.Mid)
        val high = slice.hasObstacleAt(lane, Height.High)

        if low && high then
          moveToSafeLane(lane, slice)
        else if low then
          Action.Jump
        else if mid then
          Action.Duck
        else
          Action.KeepRunning

  private def moveToSafeLane(
                              currentLane: Lane,
                              slice: TunnelSlice
                            ): Action =

    val candidates = currentLane match
      case Lane.Left =>
        List((Lane.Center, Action.MoveRight))

      case Lane.Center =>
        List(
          (Lane.Left, Action.MoveLeft),
          (Lane.Right, Action.MoveRight)
        )

      case Lane.Right =>
        List((Lane.Center, Action.MoveLeft))

    candidates.find { case (lane, _) =>
      !slice.hasObstacleAt(lane, Height.Low) &&
        !slice.hasObstacleAt(lane, Height.Mid) &&
        !slice.hasObstacleAt(lane, Height.High)
    } match
      case Some((_, action)) => action
      case None => Action.KeepRunning