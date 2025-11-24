package com.bharatsim.examples.epidemiology.typhoid

import com.bharatsim.engine.Context
import com.bharatsim.engine.listeners.CSVSpecs
import com.bharatsim.examples.epidemiology.typhoid.states._
import com.bharatsim.engine.basicConversions.decoders.DefaultDecoders._

class TyphoidOutputSpec(context: Context) extends CSVSpecs {
  override def getHeaders: List[String] =
    List(
      "Step",
      "Susceptible",
      "Prepatent",
      "Acute",
      "Subclinical",
      "Chronic",
      "Recovered",
      "Dead",
      "EnvironmentalContagion",
      "InfectionPressure"
    )

  override def getRows(): List[List[Any]] = {
    val graphProvider = context.graphProvider
    val label = "TyphoidAgent"

    // Count agents in each state by checking activeState type
    val allAgents =
      graphProvider.fetchNodes(label).map(_.as[TyphoidAgent]).toList
    val susceptibleCount = allAgents.count(_.isSusceptible)
    val prepatentCount = allAgents.count(_.isPrepatent)
    val acuteCount = allAgents.count(_.isAcute)
    val subclinicalCount = allAgents.count(_.isSubclinical)
    val chronicCount = allAgents.count(_.isChronic)
    val recoveredCount = allAgents.count(_.isRecovered)
    val deadCount = allAgents.count(_.isDead)

    Map(
      "Step" -> context.getCurrentStep,
      "Susceptible" -> susceptibleCount,
      "Prepatent" -> prepatentCount,
      "Acute" -> acuteCount,
      "Subclinical" -> subclinicalCount,
      "Chronic" -> chronicCount,
      "Recovered" -> recoveredCount,
      "Dead" -> deadCount,
      "EnvironmentalContagion" -> Environment.environmentalContagion,
      "InfectionPressure" -> Environment.infectionPressure(
        context.getCurrentStep
      )
    )

    val row = List(
      context.getCurrentStep,
      susceptibleCount,
      prepatentCount,
      acuteCount,
      subclinicalCount,
      chronicCount,
      recoveredCount,
      deadCount,
      Environment.environmentalContagion,
      Environment.infectionPressure(context.getCurrentStep)
    )

    List(row)
  }
}
