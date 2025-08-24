object LinearRegAnomalyDetector extends AnomalyDetector {
  import Util._

  // model: Map["PAIR:fi,fj" -> s"lin,a,b,thr"]
  override def learn(normal: TimeSeries): Map[String, String] = {
    val feats = normal.features
    val series = feats.map(f => f -> normal.getValues(f).get).toMap
    val best = bestCorrelations(feats, series)

    best.collect{
      case (fi, fj, r) if r >= 0.9 =>
        val pts = series(fi).zip(series(fj)).map{ case (x,y) => new Point(x,y) }.toArray
        val line = new Line(pts)
        val maxDist = pts.map(p => line.dist(p)).max
        val key = s"PAIR:$fi,$fj"
        val value = s"lin,${line.a},${line.b},$maxDist"
        key -> value
    }.toMap
  }

  override def detect(model: Map[String, String], test: TimeSeries): Vector[(String, Int)] = {
    val pairs = model.keys.filter(_.startsWith("PAIR:")).toVector
    pairs.flatMap{ key =>
      val pair = key.stripPrefix("PAIR:")
      val Array(fi, fj) = pair.split(",")
      val Array(_, aStr, bStr, thrStr) = model(key).split(",")
      val a = aStr.toDouble; val b = bStr.toDouble; val thr = thrStr.toDouble
      val xs = test.getValues(fi).getOrElse(Vector.empty[Double])
      val ys = test.getValues(fj).getOrElse(Vector.empty[Double])
      val n = math.min(xs.length, ys.length)
      (0 until n).toVector.collect{
        case i if math.abs(ys(i) - (a*xs(i) + b)) > thr => (s"$fi,$fj", i)
      }
    }
  }
}
