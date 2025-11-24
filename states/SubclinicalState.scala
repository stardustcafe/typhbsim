package com.bharatsim.examples.epidemiology.typhoid.states

import com.bharatsim.engine.Context
import com.bharatsim.engine.fsm.State
import com.bharatsim.engine.models.StatefulAgent
import com.bharatsim.engine.utils.Probability.biasedCoinToss
import com.bharatsim.examples.epidemiology.typhoid.Environment
import com.bharatsim.engine.basicConversions.decoders.DefaultDecoders._
import com.bharatsim.engine.basicConversions.encoders.DefaultEncoders._
import scala.util.Random

case class SubclinicalState(meanDuration: Double, stdDuration: Double = 5.0)
    extends State {

  private var enteredAtTick: Int = 0
  private var willBeChronic: Boolean = false
  private var actualDuration: Int = 0

  override def enterAction(context: Context, agent: StatefulAgent): Unit = {
    enteredAtTick = context.getCurrentStep
    willBeChronic = biasedCoinToss(0.05)
    // Sample duration from Gaussian distribution
    actualDuration =
      math.max(1, (Random.nextGaussian() * stdDuration + meanDuration).toInt)
  }

  override def perTickAction(context: Context, agent: StatefulAgent): Unit = {
    // Shed to environment
    Environment.shedContagion()
  }

  def shouldProgressToChronic(
      context: Context,
      agent: StatefulAgent
  ): Boolean = {
    val ticksSpent = context.getCurrentStep - enteredAtTick
    ticksSpent >= actualDuration && willBeChronic
  }

  def shouldProgressToRecovered(
      context: Context,
      agent: StatefulAgent
  ): Boolean = {
    val ticksSpent = context.getCurrentStep - enteredAtTick
    ticksSpent >= actualDuration && !willBeChronic
  }

  addTransition(
    when = shouldProgressToChronic,
    to = context => ChronicState()
  )

  addTransition(
    when = shouldProgressToRecovered,
    to = context => RecoveredState(180.0, 30.0) // Mean 180 days, std 30 days
  )
}
