//> using scala 3.8.1

//> using dep io.github.quafadas::scautable::0.0.35
//> using dep io.github.quafadas::dedav4s::0.10.5
//> using dep io.github.quafadas::vecxt_re::0.0.36-79-a5a828-DIRTYbba573f4

//> using javaOpt "--add-modules=jdk.incubator.vector"

//> using resourceDir "data"

import io.github.quafadas.table.{*, given}
import io.github.quafadas.plots.SetupVega.{*, given}
import vecxt.all.{*, given}
import io.circe.syntax.*
import vecxt_re.all.*
import vecxt_re.TrendAnalysis
import viz.PlotTargets.desktopBrowser
import vecxt_re.Mixed
import vecxt_re.HillEstimator
import vecxt_re.Tower
import vecxt_re.ReportDenominator

type InterestingCols = (
    "CAT Name",
    "Event Name",
    "Event Start",
    "Year",
    "Type",
    "ORIGINAL LOSS VALUE",
    "NORMALISED LOSS VALUE (2022)"
)

type Data = Vector[(`CAT Name`: String, `Event Name`: String, date: String, Year: Int, Type: String, amount: Double, normalisedAmount: Double, NormalisationFactor: Double, OriginaLoss: String, NormLoss: String)]

@main def icaAnalysis =

  /** Parameters
    */
  val threshold = 700e6
  val rollingAverageWindow = 5
  val startYear = 2005
  val calibrationPeriod = (startYear to 2025).toSet
  val nitrs = 10000
  val filterNotPeril = "Cyclone"

  /** Load Data
    */
  val eventData = Setup.readData(threshold, startYear, filterNotPeril)
  eventData.take(15).ptbln

  val (freq, sev) = calibrate(eventData, calibrationPeriod, rollingAverageWindow, threshold)

  val itrsCount = Array.fill(nitrs)(freq.sample)
  val numEvents = itrsCount.sumSIMD
  val events = Array.fill(numEvents)(sev.sample)

  val itrs = itrsCount.countsToIdx

  val t = Tower.oneAt100(2e9, Vector(1e9, 1e9))

  println(t.show)

  val (ceded, retained, split) = t.splitAmntFast(itrs, events)

  split.map(_.lossReport(nitrs, itrs, ReportDenominator.FirstLimit)).ptbln


