object SumSqrAnomalyDetector extends AnomalyDetector {
  import Util._

  // model: Map["PAIR:fi,fj" -> s"sumsqr,thr"]
  override def learn(normal: TimeSeries): Map[String, String] = {
    val feats = normal.features
    val series = feats.map(f => f -> normal.getValues(f).get).toMap
    val best = bestCorrelations(feats, series)

    best.collect{
      case (fi, fj, r) if r >= 0.9 =>
        val pts = series(fi).zip(series(fj)).map{ case (x,y) => new Point(x,y) }.toVector
        val sums = sumSqrDistances(pts)
        val thr = sums.max
        val key = s"PAIR:$fi,$fj"
        val value = s"sumsqr,$thr"
        key -> value
    }.toMap
  }

  override def detect(model: Map[String, String], test: TimeSeries): Vector[(String, Int)] = {
    val pairs = model.keys.filter(_.startsWith("PAIR:")).toVector
    pairs.flatMap{ key =>
      val pair = key.stripPrefix("PAIR:")
      val Array(fi, fj) = pair.split(",")
      val Array(_, thrStr) = model(key).split(",")
      val thr = thrStr.toDouble
      val pts = test.getValues(fi).getOrElse(Vector.empty[Double])
        .zip(test.getValues(fj).getOrElse(Vector.empty[Double]))
        .map{ case (x,y) => new Point(x,y) }.toVector
      val sums = sumSqrDistances(pts)
      sums.zipWithIndex.collect{ case (s,i) if s > thr => (s"$fi,$fj", i) }
    }
  }
}
