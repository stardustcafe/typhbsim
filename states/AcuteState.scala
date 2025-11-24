package com.bharatsim.examples.epidemiology.typhoid.states

import com.bharatsim.engine.Context
import com.bharatsim.engine.fsm.State
import com.bharatsim.engine.models.StatefulAgent
import com.bharatsim.engine.utils.Probability.biasedCoinToss
import com.bharatsim.examples.epidemiology.typhoid.{Environment, TyphoidAgent}
import com.bharatsim.engine.basicConversions.decoders.DefaultDecoders._
import com.bharatsim.engine.basicConversions.encoders.DefaultEncoders._
import scala.util.Random

case class AcuteState(meanDuration: Double, stdDuration: Double = 3.0)
    extends State {

  private var enteredAtTick: Int = 0
  private var willBeChronic: Boolean = false
  private var hasDied: Boolean = false
  private var actualDuration: Int = 0

  override def enterAction(context: Context, agent: StatefulAgent): Unit = {
    enteredAtTick = context.getCurrentStep
    willBeChronic = biasedCoinToss(0.1)
    hasDied = false
    // Sample duration from Gaussian distribution
    actualDuration =
      math.max(1, (Random.nextGaussian() * stdDuration + meanDuration).toInt)
  }

  override def perTickAction(context: Context, agent: StatefulAgent): Unit = {
    // Shed to environment
    Environment.shedContagion()
  }

  def shouldDie(context: Context, agent: StatefulAgent): Boolean = {
    if (hasDied) return false
    val ticksSpent = context.getCurrentStep - enteredAtTick
    val typhoidAgent = agent.asInstanceOf[TyphoidAgent]
    // Age-based case fatality rate for acute typhoid
    val cfr =
      if (typhoidAgent.age < 5) 0.04 // 4% for young children
      else if (typhoidAgent.age > 60) 0.03 // 3% for elderly
      else 0.01 // 1% for adults
    val shouldDieNow = ticksSpent >= actualDuration && biasedCoinToss(cfr)
    if (shouldDieNow) hasDied = true
    shouldDieNow
  }

  def shouldProgressToChronic(
      context: Context,
      agent: StatefulAgent
  ): Boolean = {
    val ticksSpent = context.getCurrentStep - enteredAtTick
    ticksSpent >= actualDuration && willBeChronic && !hasDied
  }

  def shouldProgressToRecovered(
      context: Context,
      agent: StatefulAgent
  ): Boolean = {
    val ticksSpent = context.getCurrentStep - enteredAtTick
    ticksSpent >= actualDuration && !willBeChronic && !hasDied
  }

  addTransition(
    when = shouldDie,
    to = context => DeadState()
  )

  addTransition(
    when = shouldProgressToChronic,
    to = context => ChronicState()
  )

  addTransition(
    when = shouldProgressToRecovered,
    to = context => RecoveredState(180.0, 30.0) // Mean 180 days, std 30 days
  )
}
