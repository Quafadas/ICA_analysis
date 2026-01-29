
import io.github.quafadas.table.{*, given}
import io.github.quafadas.plots.SetupVega.{*, given}
import vecxt.all.{*, given}
import io.circe.syntax.*
import vecxt_re.all.*
import vecxt_re.TrendAnalysis
import viz.PlotTargets.doNothing

object Setup:
  def readData(threshold: Double, startYear: Int, filterNotPeril: String) =
    val xl = Excel.resource("ICA-Historical-Normalised-Catastrophe-Master-Updated-October-2025.xlsx", "ICA_DETAILED_HISTORICAL_CATASTR", "A11:W751", TypeInferrer.FromAllRows)

    val data = xl
      .toVector
      .columns[InterestingCols]
      .filter(_.`ORIGINAL LOSS VALUE`.isDefined)
      .filter(_.`NORMALISED LOSS VALUE (2022)`.isDefined)
      .mapColumn["ORIGINAL LOSS VALUE", Double](_.get)
      .mapColumn["NORMALISED LOSS VALUE (2022)", Double](_.get)
      .addColumn["NormalisationFactor", Double] { row =>
        row.`NORMALISED LOSS VALUE (2022)` / row.`ORIGINAL LOSS VALUE`
      }
      .addColumn["OriginaLoss", String] { r =>
        f"${r.`ORIGINAL LOSS VALUE`}%,.0f" // use %,.2f for two decimal places
      }
      .addColumn["NormLoss", String] { r =>
        f"${r.`NORMALISED LOSS VALUE (2022)`}%,.0f"
      }

    val toPlot = data
      .renameColumn["Event Start", "date"]
      .renameColumn["ORIGINAL LOSS VALUE", "amount"]
      .renameColumn["NORMALISED LOSS VALUE (2022)", "normalisedAmount"]

    val threholdApplied = toPlot
      .filter(_.Year >= startYear)
      .filter(_.normalisedAmount >= threshold)
      .filterNot(_.Type == filterNotPeril)



    println("===")
    println(threholdApplied.length + " events above threshold")
    println(threholdApplied.column["Type"].toSet + " event types in calibration" )
    println("===")
    threholdApplied