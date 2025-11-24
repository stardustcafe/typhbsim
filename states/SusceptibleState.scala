package com.bharatsim.examples.epidemiology.typhoid.states

import com.bharatsim.engine.Context
import com.bharatsim.engine.fsm.State
import com.bharatsim.engine.models.StatefulAgent
import com.bharatsim.engine.utils.Probability.biasedCoinToss
import com.bharatsim.examples.epidemiology.typhoid.Environment
import com.bharatsim.engine.basicConversions.decoders.DefaultDecoders._
import com.bharatsim.engine.basicConversions.encoders.DefaultEncoders._

case class SusceptibleState() extends State {

  def shouldBeInfected(context: Context, agent: StatefulAgent): Boolean = {
    val dayOfYear = context.getCurrentStep % 365
    val infectionPressure = Environment.infectionPressure(dayOfYear)
    biasedCoinToss(infectionPressure)
  }

  addTransition(
    when = shouldBeInfected,
    to = context => PrepatentState(10.0, 2.0) // Mean 10 days, std 2 days
  )
}
