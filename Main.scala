package com.bharatsim.examples.epidemiology.typhoid

import java.util.Date
import com.bharatsim.engine.ContextBuilder._
import com.bharatsim.engine._
import com.bharatsim.engine.actions.StopSimulation
import com.bharatsim.engine.basicConversions.decoders.DefaultDecoders._
import com.bharatsim.engine.basicConversions.encoders.DefaultEncoders._
import com.bharatsim.engine.dsl.SyntaxHelpers._
import com.bharatsim.engine.execution.Simulation
import com.bharatsim.engine.graph.ingestion.{GraphData, Relation}
import com.bharatsim.engine.listeners.{
  CsvOutputGenerator,
  SimulationListenerRegistry
}
import com.bharatsim.engine.utils.Probability.biasedCoinToss
import com.bharatsim.examples.epidemiology.sir.{House, Office, School}
import com.bharatsim.examples.epidemiology.typhoid.states._
import com.typesafe.scalalogging.LazyLogging

object Main extends LazyLogging {

  // Configuration flags
  private val useGeneratedPopulation = true
  private val generatedPopulationSize = 100000
  private val initialInfectedFraction = 0.01

  final val inverse_dt = 2
  final val dt: Double = 1f / inverse_dt
  var myTick: ScheduleUnit = new ScheduleUnit(1)
  var myDay: ScheduleUnit = new ScheduleUnit(myTick * inverse_dt)

  def main(args: Array[String]): Unit = {
    val simulation = Simulation()

    simulation.ingestData(implicit context => {
      if (useGeneratedPopulation) {
        logger.info(
          s"Generating population of $generatedPopulationSize agents..."
        )
        val csvPath = PopulationGenerator.generatePopulation(
          generatedPopulationSize,
          "src/main/resources/generated_population.csv"
        )
        ingestCSVData(csvPath, csvDataExtractor)
      } else {
        ingestCSVData("src/main/resources/citizen.csv", csvDataExtractor)
      }
      logger.debug("Ingestion done")
    })

    simulation.defineSimulation(implicit context => {
      create12HourSchedules()

      registerAction(
        StopSimulation,
        (c: Context) => {
          c.getCurrentStep >= 60 // Run for 2 years
        }
      )

      registerAgent[TyphoidAgent]

      // Register all states
      registerState[SusceptibleState]
      registerState[PrepatentState]
      registerState[AcuteState]
      registerState[SubclinicalState]
      registerState[ChronicState]
      registerState[RecoveredState]
      registerState[DeadState]

      val currentTime = new Date().getTime

      SimulationListenerRegistry.register(
        new CsvOutputGenerator(
          "src/main/resources/typhoid_output_" + currentTime + ".csv",
          new TyphoidOutputSpec(context)
        )
      )
    })

    simulation.onCompleteSimulation { implicit context =>
      logger.info("Simulation completed")
      teardown()
    }

    val startTime = System.currentTimeMillis()
    simulation.run()
    val endTime = System.currentTimeMillis()
    logger.info("Total time: {} s", (endTime - startTime) / 1000)
  }

  private def create12HourSchedules()(implicit context: Context): Unit = {
    val employeeSchedule = (myDay, myTick)
      .add[House](0, 0)
      .add[Office](1, 1)

    val studentSchedule = (myDay, myTick)
      .add[House](0, 0)
      .add[School](1, 1)

    val homeSchedule = (myDay, myTick)
      .add[House](0, 1)

    registerSchedules(
      (
        homeSchedule,
        (agent: com.bharatsim.engine.models.Agent, _: Context) => {
          val typhoidAgent = agent.asInstanceOf[TyphoidAgent]
          typhoidAgent.age < 5 // Young children stay home
        },
        1
      ),
      (
        employeeSchedule,
        (agent: com.bharatsim.engine.models.Agent, _: Context) => {
          val typhoidAgent = agent.asInstanceOf[TyphoidAgent]
          typhoidAgent.age >= 18
        },
        2
      ),
      (
        studentSchedule,
        (agent: com.bharatsim.engine.models.Agent, _: Context) => {
          val typhoidAgent = agent.asInstanceOf[TyphoidAgent]
          typhoidAgent.age >= 5 && typhoidAgent.age < 18
        },
        3
      )
    )
  }

  private def csvDataExtractor(
      map: Map[String, String]
  )(implicit context: Context): GraphData = {
    val citizenId = map("Agent_ID").toLong
    val age = map("Age").toInt

    val homeId = map("HHID").toLong
    val schoolId = map("school_id").toLong
    val officeId = map("WorkPlaceID").toLong

    val citizen = TyphoidAgent(
      id = citizenId,
      age = age,
      gender = if (biasedCoinToss(0.5)) 0 else 1
    )

    // Set initial state - must call setInitialState separately for each type
    // to ensure correct implicit encoder/decoder is found
    if (biasedCoinToss(initialInfectedFraction)) {
      citizen.setInitialState(
        PrepatentState(10.0, 2.0)
      ) // Mean 10 days, std 2 days
    } else {
      citizen.setInitialState(SusceptibleState())
    }

    val home = House(homeId)
    val staysAt = Relation[TyphoidAgent, House](citizenId, "STAYS_AT", homeId)
    val memberOf = Relation[House, TyphoidAgent](homeId, "HOUSES", citizenId)

    val graphData = GraphData()
    graphData.addNode(citizenId, citizen)
    graphData.addNode(homeId, home)
    graphData.addRelations(staysAt, memberOf)

    if (age >= 18) {
      val office = Office(officeId)
      val worksAt =
        Relation[TyphoidAgent, Office](citizenId, "WORKS_AT", officeId)
      val employerOf =
        Relation[Office, TyphoidAgent](officeId, "EMPLOYER_OF", citizenId)

      graphData.addNode(officeId, office)
      graphData.addRelations(worksAt, employerOf)
    } else if (age >= 5) {
      val school = School(schoolId)
      val studiesAt =
        Relation[TyphoidAgent, School](citizenId, "STUDIES_AT", schoolId)
      val studentOf =
        Relation[School, TyphoidAgent](schoolId, "STUDENT_OF", citizenId)

      graphData.addNode(schoolId, school)
      graphData.addRelations(studiesAt, studentOf)
    }

    graphData
  }
}
