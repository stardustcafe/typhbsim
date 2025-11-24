package com.bharatsim.examples.epidemiology.typhoid.states

import com.bharatsim.engine.Context
import com.bharatsim.engine.fsm.State
import com.bharatsim.engine.models.StatefulAgent
import com.bharatsim.engine.utils.Probability.biasedCoinToss
import com.bharatsim.examples.epidemiology.typhoid.{Environment, TyphoidAgent}
import com.bharatsim.engine.basicConversions.decoders.DefaultDecoders._
import com.bharatsim.engine.basicConversions.encoders.DefaultEncoders._
import scala.util.Random

case class PrepatentState(meanDuration: Double, stdDuration: Double = 2.0)
    extends State {

  private var enteredAtTick: Int = 0
  private var willBeAcute: Boolean = false
  private var actualDuration: Int = 0

  override def enterAction(context: Context, agent: StatefulAgent): Unit = {
    enteredAtTick = context.getCurrentStep
    willBeAcute = biasedCoinToss(0.5)
    // Sample duration from Gaussian distribution
    actualDuration =
      math.max(1, (Random.nextGaussian() * stdDuration + meanDuration).toInt)
  }

  override def perTickAction(context: Context, agent: StatefulAgent): Unit = {
    // Shed to environment
    Environment.shedContagion()
  }

  def shouldProgressToAcute(context: Context, agent: StatefulAgent): Boolean = {
    val ticksSpent = context.getCurrentStep - enteredAtTick
    ticksSpent >= actualDuration && willBeAcute
  }

  def shouldProgressToSubclinical(
      context: Context,
      agent: StatefulAgent
  ): Boolean = {
    val ticksSpent = context.getCurrentStep - enteredAtTick
    ticksSpent >= actualDuration && !willBeAcute
  }

  addTransition(
    when = shouldProgressToAcute,
    to = context => AcuteState(14.0, 3.0) // Mean 14 days, std 3 days
  )

  addTransition(
    when = shouldProgressToSubclinical,
    to = context => SubclinicalState(28.0, 5.0) // Mean 28 days, std 5 days
  )
}
