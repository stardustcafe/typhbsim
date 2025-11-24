package com.bharatsim.examples.epidemiology.typhoid.states

import com.bharatsim.engine.Context
import com.bharatsim.engine.fsm.State
import com.bharatsim.engine.models.StatefulAgent
import com.bharatsim.engine.basicConversions.decoders.DefaultDecoders._
import com.bharatsim.engine.basicConversions.encoders.DefaultEncoders._
import scala.util.Random

case class RecoveredState(
    meanImmunityDuration: Double,
    stdImmunityDuration: Double = 30.0
) extends State {

  private var enteredAtTick: Int = 0
  private var actualDuration: Int = 0

  override def enterAction(context: Context, agent: StatefulAgent): Unit = {
    enteredAtTick = context.getCurrentStep
    // Sample immunity duration from Gaussian distribution
    actualDuration = math.max(
      1,
      (Random.nextGaussian() * stdImmunityDuration + meanImmunityDuration).toInt
    )
  }

  def shouldLoseImmunity(context: Context, agent: StatefulAgent): Boolean = {
    val ticksSpent = context.getCurrentStep - enteredAtTick
    ticksSpent >= actualDuration
  }

  addTransition(
    when = shouldLoseImmunity,
    to = context => SusceptibleState()
  )
}
