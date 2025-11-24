package com.bharatsim.examples.epidemiology.typhoid.states

import com.bharatsim.engine.Context
import com.bharatsim.engine.fsm.State
import com.bharatsim.engine.models.StatefulAgent
import com.bharatsim.engine.utils.Probability.biasedCoinToss
import com.bharatsim.examples.epidemiology.typhoid.{Environment, TyphoidAgent}
import com.bharatsim.engine.basicConversions.decoders.DefaultDecoders._
import com.bharatsim.engine.basicConversions.encoders.DefaultEncoders._

case class ChronicState() extends State {

  override def perTickAction(context: Context, agent: StatefulAgent): Unit = {
    // Chronic carriers continuously shed
    Environment.shedContagion()
  }

  // Chronic carriers have ongoing mortality risk (lower than acute)
  def shouldDie(context: Context, agent: StatefulAgent): Boolean = {
    val typhoidAgent = agent.asInstanceOf[TyphoidAgent]
    // Annual mortality rate ~0.5%, converted to per-tick (assuming 365 ticks/year)
    val annualMortalityRate = if (typhoidAgent.age > 60) 0.01 else 0.005
    val dailyMortalityRate = annualMortalityRate / 365.0
    biasedCoinToss(dailyMortalityRate)
  }

  addTransition(
    when = shouldDie,
    to = context => DeadState()
  )
}
