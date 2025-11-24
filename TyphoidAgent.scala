package com.bharatsim.examples.epidemiology.typhoid

import com.bharatsim.engine.basicConversions.decoders.DefaultDecoders._
import com.bharatsim.engine.basicConversions.encoders.DefaultEncoders._
import com.bharatsim.engine.graph.GraphNode
import com.bharatsim.engine.models.{Network, StatefulAgent}
import com.bharatsim.examples.epidemiology.sir.{House, Office, School}
import com.bharatsim.examples.epidemiology.typhoid.states._

case class TyphoidAgent(
    id: Long,
    age: Int,
    gender: Int, // 0=Male, 1=Female
    vaccinationStatus: Boolean = false,
    daysInState: Int = 0
) extends StatefulAgent {

  def decodeNode(classType: String, node: GraphNode): Network = {
    classType match {
      case "House"  => node.as[House]
      case "Office" => node.as[Office]
      case "School" => node.as[School]
    }
  }

  def isSusceptible: Boolean = activeState.isInstanceOf[SusceptibleState]
  def isPrepatent: Boolean = activeState.isInstanceOf[PrepatentState]
  def isAcute: Boolean = activeState.isInstanceOf[AcuteState]
  def isSubclinical: Boolean = activeState.isInstanceOf[SubclinicalState]
  def isChronic: Boolean = activeState.isInstanceOf[ChronicState]
  def isRecovered: Boolean = activeState.isInstanceOf[RecoveredState]
  def isDead: Boolean = activeState.isInstanceOf[DeadState]
  def isVaccinated: Boolean = this.vaccinationStatus

  def vaccinate(): Unit = updateParam("vaccinationStatus", true)

  addRelation[House]("STAYS_AT")
  addRelation[Office]("WORKS_AT")
  addRelation[School]("STUDIES_AT")
}
