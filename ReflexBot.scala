package runner.bots

import runner.*


class ReflexBot(seed: Long = 202L) extends CyberBot:

  override def name: String = "ReflexBot"

  private def canEnter(slice: TunnelSlice, target: Option[Lane]) : Boolean =
    target.exists(lane_candidate => !slice.hasObstacleAt(lane_candidate,Height.Low) && !slice.hasObstacleAt(lane_candidate,Height.Mid))

  override def decide(observation: Observation): Action =
    val lane = observation.hero.lane
    val slice = observation.upcoming.head

    val low = slice.hasObstacleAt(lane, Height.Low)
    val mid = slice.hasObstacleAt(lane, Height.Mid)
    val high = slice.hasObstacleAt(lane, Height.High)

    if !low && !mid then Action.KeepRunning
    else if !low then Action.Duck
    else if !high then Action.Jump
    else
      if canEnter(slice, lane.left) then Action.MoveLeft
      else if canEnter(slice, lane.right) then Action.MoveRight
      else Action.KeepRunning
