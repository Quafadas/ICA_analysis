
import io.github.quafadas.table.{*, given}
import io.github.quafadas.plots.SetupVega.{*, given}
import vecxt.all.{*, given}
import io.circe.syntax.*
import vecxt_re.all.*
import vecxt_re.TrendAnalysis
import vecxt_re.Mixed
import vecxt_re.HillEstimator

def calibrate(eventData: Data, calibrationPeriod: Set[Int], rollingAverageWindow: Int, threshold: Double)(using viz.LowPriorityPlotTarget)  : (freq: Poisson, severity: Mixed) =

  val counts = eventData
    .groupMapReduce(_.Year)(_ => 1)(_ + _)
    .toSeq
    .sortBy(_._1)
    .toSeq
    .map((year, count) =>
      (year = year, count = count)
    ) // note that there is unexpired risk from Oct - Dec that we do not consider here.

  // not all years may be present in the data, so we need to add missing years with count 0
  val missingYears = calibrationPeriod.diff(counts.map(_.year.toInt).toSet).toSeq
  val missingCounts = missingYears.map(y => (year = y, count = 0))
  val missingAmounts = missingYears.map(y => (year = y, amount = 0.0))

  val allCounts = (counts ++ missingCounts).sortBy(_.year.toInt)
  val samples = allCounts.map(_.count).toArray
  val mv = samples.meanAndVariance


  val annualAmouts = (eventData
    .groupMapReduce(_.Year)(_.normalisedAmount)(_ + _)
    .toSeq
    .map((year, amount) => (year = year, amount = amount)) ++ missingAmounts)
    .sortBy(_.year.toInt)


  val rollingAverages = annualAmouts
    .sliding(rollingAverageWindow)
    .map(s =>
      (
        endYear = s.map(_.year).last.toString(),
        rollingAverage = s.map(_.amount).sum / rollingAverageWindow.toDouble
      )
    )
    .toVector

  // println diagnostic tables
  if false then
    allCounts.ptbln
    annualAmouts.ptbln
    rollingAverages.ptbln
    println(
      "Dispersion Check : " + f"mean = ${mv.mean}%.2f, variance = ${mv.variance}%.2f  variance / mean = ${mv.variance / mv.mean}%.2f"
    )
  val stemPlot = VegaPlot.fromResource("stemPlot.vl.json")
  val br = VegaPlot.fromResource("bar.vl.json")

  br.plot(
    _.title := s"Number of Catastrophe Events Above $$${f"${threshold.toInt}%,.0f"} by Year",
    _.data.values := allCounts.mapColumn["year", String](_.toString()).asJson
  )

  stemPlot.plot(
    _.title := "Insurance Council Of Australia - Historical Catastrophe Losses",
    _.datasets.stemData := eventData
      .columns[
        (
            "date",
            "amount",
            "normalisedAmount",
            "Event Name",
            "OriginaLoss",
            "NormLoss"
        )
      ]
      .asJson,
    _.datasets.rollingAverageData := rollingAverages.asJson
  )

  // Fit a distribution to the counts
  println("\n=== Fitting distributions to annual counts ===\n")
  val (fitted, converged) = NegativeBinomial.mle(allCounts.map(_.count).toArray)

  assert(converged, "Negative Binomial MLE did not converge")

  fitted match
    case p: Poisson =>
      println(s"Fitted Poisson with lambda = ${p.lambda}")
      p.plotEcdfVsCdf(samples)
      p.plotRootogram(samples)
      p.plotPearsonResiduals(samples)
      val checkTrend = TrendAnalysis.fitTrend(p)(allCounts.map(_.year.toInt).toVector, samples)

      println(checkTrend.summary)

      p.plotTrend(allCounts.map(_.year.toInt).toVector, samples)

    case NegativeBinomial(a, b) =>
      println(s"Fitted Negative Binomial with a = $a, b = $b")

  println("\n=== Fitting Severity distributions to event amounts ===\n")
  val eventSamples = eventData.map(_.normalisedAmount).toArray

  // Hill estimator plot for tail calibration.
  val hp = HillEstimator.hillPlot(eventSamples)
  hp.plotHill
  hp.findStableRegion().fold{ println("no stalbe region")}(r =>
      println(
        f"Identified stable region for Hill estimator between indices ${r.bestStart} and ${r.bestEnd} with estimate = ${r.meanEstimate}%.2f"
      )
    )

  val pick = PickandsEstimator(eventSamples, 3)

  // not enougnh data here
  // val pickandPlot = PickandsEstimator.pickandsPlot(eventSamples, 3)
  // pickandPlot.plotPickands

  val sev = Mixed.fromValues(eventSamples, 1.75e9, 2 )

  sev.plotLogLogVsSample(eventSamples, threshold)

  (freq = fitted.asInstanceOf[Poisson], severity = sev)