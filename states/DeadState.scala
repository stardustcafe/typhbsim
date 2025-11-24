package com.bharatsim.examples.epidemiology.typhoid.states

import com.bharatsim.engine.Context
import com.bharatsim.engine.fsm.State
import com.bharatsim.engine.models.StatefulAgent
import com.bharatsim.engine.basicConversions.decoders.DefaultDecoders._
import com.bharatsim.engine.basicConversions.encoders.DefaultEncoders._

/** Terminal state for deceased agents No transitions out, no disease
  * progression, no shedding
  */
case class DeadState() extends State {

  override def enterAction(context: Context, agent: StatefulAgent): Unit = {
    // Agent has died - no further actions needed
  }

  override def perTickAction(context: Context, agent: StatefulAgent): Unit = {
    // Dead agents do not perform any actions
  }

  // No transitions - this is a terminal state
}
