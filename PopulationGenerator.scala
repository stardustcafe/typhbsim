package com.bharatsim.examples.epidemiology.typhoid

import java.io.{File, PrintWriter}
import scala.util.Random

object PopulationGenerator {

  // Age distribution based on demographic pyramid
  // 0-14: 30%, 15-59: 60%, 60+: 10%
  private val ageDistribution = Map(
    (0, 14) -> 0.30,
    (15, 59) -> 0.60,
    (60, 90) -> 0.10
  )

  private val random = new Random(42) // Fixed seed for reproducibility

  /** Generate a synthetic population CSV file
    * @param populationSize
    *   Number of agents to generate
    * @param outputPath
    *   Path to output CSV file
    * @return
    *   Path to generated CSV file
    */
  def generatePopulation(populationSize: Int, outputPath: String): String = {
    val file = new File(outputPath)
    file.getParentFile.mkdirs()

    val writer = new PrintWriter(file)

    // Write header
    writer.println(
      "Agent_ID,Age,PublicTransport_Jobs,essential_worker,Adherence_to_Intervention,AdminUnitName,H_Lat,H_Lon,HHID,school_id,WorkPlaceID"
    )

    // Generate agents
    var householdId = 1
    var schoolId = 1
    var workplaceId = 1
    val avgHouseholdSize = 4.5
    var agentsInCurrentHousehold = 0

    for (agentId <- 1 to populationSize) {
      val age = generateAge()
      val gender = if (random.nextDouble() < 0.52) 0 else 1 // Slight male bias
      val publicTransport = if (random.nextDouble() < 0.3) 1 else 0
      val essentialWorker =
        if (age >= 18 && age <= 65 && random.nextDouble() < 0.15) 1 else 0
      val adherence = 0.5 + random.nextDouble() * 0.5 // 0.5 to 1.0

      // Location (random coordinates)
      val lat = random.nextDouble()
      val lon = random.nextDouble()

      // School and workplace assignment
      val schoolIdValue = if (age >= 5 && age <= 17) schoolId else 0
      val workplaceIdValue = if (age >= 18 && age <= 65) workplaceId else 0

      // Write agent row
      writer.println(
        s"$agentId,$age,$publicTransport,$essentialWorker,$adherence,generated_village,$lat,$lon,$householdId,$schoolIdValue,$workplaceIdValue"
      )

      // Household management
      agentsInCurrentHousehold += 1
      if (
        agentsInCurrentHousehold >= avgHouseholdSize + random.nextGaussian()
      ) {
        householdId += 1
        agentsInCurrentHousehold = 0
      }

      // Cycle through schools and workplaces
      if (agentId % 50 == 0) schoolId = (schoolId % 20) + 1
      if (agentId % 100 == 0) workplaceId = (workplaceId % 50) + 1
    }

    writer.close()
    println(s"Generated population of $populationSize agents at $outputPath")
    outputPath
  }

  /** Generate age based on demographic distribution
    */
  private def generateAge(): Int = {
    val rand = random.nextDouble()
    var cumulative = 0.0

    for (((minAge, maxAge), proportion) <- ageDistribution) {
      cumulative += proportion
      if (rand <= cumulative) {
        return minAge + random.nextInt(maxAge - minAge + 1)
      }
    }

    // Fallback (should not reach here)
    random.nextInt(90)
  }

  /** Main method for standalone testing
    */
  def main(args: Array[String]): Unit = {
    val size = if (args.length > 0) args(0).toInt else 100000
    val path =
      if (args.length > 1) args(1)
      else "src/main/resources/generated_population.csv"
    generatePopulation(size, path)
  }
}
