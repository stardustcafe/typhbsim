package com.bharatsim.examples.epidemiology.typhoid

import scala.util.Random

object Environment {
  var environmentalContagion: Double = 0.0
  // Parameters from spec
  val sheddingRate: Double = 0.0001
  val decayRate: Double = 0.3
  val baseTransmissionRisk: Double = 0.05
  val seasonalityMin: Double = 0.5
  val peakDay: Int = 255
  val rampDuration: Int = 45

  def updateSeasonality(dayOfYear: Int): Double = {
    val distance = Math.min(
      Math.abs(dayOfYear - peakDay),
      365 - Math.abs(dayOfYear - peakDay)
    )
    if (distance <= rampDuration) {
      seasonalityMin + (1 - seasonalityMin) * (1 - distance.toDouble / rampDuration)
    } else seasonalityMin
  }

  def dailyUpdate(dayOfYear: Int): Unit = {
    environmentalContagion *= (1 - decayRate)
  }

  def shedContagion(): Unit = {
    environmentalContagion += sheddingRate
  }

  def infectionPressure(dayOfYear: Int): Double = {
    val seasonality = updateSeasonality(dayOfYear)
    1 - Math.exp(
      -1 * environmentalContagion * baseTransmissionRisk * seasonality
    )
  }
}
