import scala.io.Source

class TimeSeries(csvFileName:String) {

  private val lines: Vector[String] = {
    val src = Source.fromFile(csvFileName)
    try src.getLines().toVector finally src.close()
  }

  require(lines.nonEmpty, "CSV is empty")

  val features: Vector[String] = lines.head.split(",").map(_.trim).toVector

  private val rows: Vector[Vector[Double]] =
    lines.tail.filter(_.nonEmpty).map{ line =>
      line.split(",").map(_.trim).toVector.map(_.toDouble)
    }.toVector

  private val columns: Vector[Vector[Double]] =
    if (rows.isEmpty) Vector.fill(features.length)(Vector.empty[Double])
    else features.indices.toVector.map{ j => rows.map(_(j)) }

  private val series: Map[String, Vector[Double]] = features.zip(columns).toMap

  // given name of a feature return in O(1) its value series
  def getValues(feature:String): Option[Vector[Double]] =
    series.get(feature)

  // given name of a feature return in O(1) its value at the given time step
  def getValue(feature:String, timeStep:Int): Option[Double] =
    getValues(feature).flatMap{ vs =>
      if (timeStep >= 0 && timeStep < vs.length) Some(vs(timeStep)) else None
    }

  // given name of a feature return its value series in the range of indices
  def getValues(feature:String, r:Range): Option[Vector[Double]] =
    getValues(feature).flatMap{ vs =>
      val idxs = r.toVector
      if (idxs.nonEmpty && idxs.forall(i => i >= 0 && i < vs.length))
        Some(idxs.map(vs).toVector)
      else None
    }
}
