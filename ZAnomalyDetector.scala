object ZAnomalyDetector extends AnomalyDetector {
  import Util._

  // model: Map[feature -> threshold as string]
  override def learn(normal: TimeSeries): Map[String, String] = {
    normal.features.map{ f =>
      val col = normal.getValues(f).getOrElse(Vector.empty[Double])
      val m = mu(col)
      val s = stddev(col)
      val thr =
        if (s == 0.0) 0.0
        else col.map(x => math.abs((x - m) / s)).max
      f -> thr.toString
    }.toMap
  }

  override def detect(model: Map[String, String], test: TimeSeries): Vector[(String, Int)] = {
    test.features.flatMap{ f =>
      val thr = model.getOrElse(f, "0.0").toDouble
      val col = test.getValues(f).getOrElse(Vector.empty[Double])
      val m = mu(col)
      val s = stddev(col)
      val zs = if (s == 0.0) col.map(_ => 0.0) else col.map(x => math.abs((x - m)/s))
      zs.zipWithIndex.collect{ case (z, idx) if z > thr => (f, idx) }
    }.toVector
  }
}
