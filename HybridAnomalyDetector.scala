object HybridAnomalyDetector extends AnomalyDetector {
  import Util._

  // model entries:
  //  - linear pairs:  "PAIR:fi,fj" -> "lin,a,b,thr"
  //  - middle pairs:  "PAIR:fi,fj" -> "circle,radius"
  //  - singles (no corr): "SINGLE:fi" -> "z,thr"
  override def learn(normal: TimeSeries): Map[String, String] = {
    val feats = normal.features
    val series = feats.map(f => f -> normal.getValues(f).get).toMap
    val best = bestCorrelations(feats, series)

    val pairModels: Map[String,String] = best.flatMap{
      case (fi, fj, r) if r >= 0.9 =>
        val pts = series(fi).zip(series(fj)).map{ case (x,y) => new Point(x,y) }.toArray
        val line = new Line(pts)
        val maxDist = pts.map(p => line.dist(p)).max
        val key = s"PAIR:$fi,$fj"
        val value = s"lin,${line.a},${line.b},$maxDist"
        Vector(key -> value)

      case (fi, fj, r) if r > 0.5 && r < 0.9 =>
        val pts = series(fi).zip(series(fj)).map{ case (x,y) => new Point(x,y) }.toVector
        val sums = sumSqrDistances(pts)
        val centerIdx = argmin(sums)
        val center = pts(centerIdx)
        val radius = pts.map(p => dist(center, p)).max
        val key = s"PAIR:$fi,$fj"
        val value = s"circle,$radius"
        Vector(key -> value)

      case _ => Vector.empty
    }.toMap

    // singles: features that *in their own scan* had no correlation > 0.5
    val singles: Map[String,String] = (0 until feats.length).toVector.flatMap{ i =>
      val fi = feats(i)
      val xi = series(fi)
      val hadCorr = (i+1 until feats.length).toVector.exists{ j =>
        math.abs(pearson(xi, series(feats(j)))) > 0.5
      }
      if (!hadCorr) {
        val m = mu(xi); val s = stddev(xi)
        val thr = if (s == 0.0) 0.0 else xi.map(x => math.abs((x - m)/s)).max
        Vector(s"SINGLE:$fi" -> s"z,$thr")
      } else Vector.empty
    }.toMap

    pairModels ++ singles
  }

  override def detect(model: Map[String, String], test: TimeSeries): Vector[(String, Int)] = {
    val pairKeys = model.keys.filter(_.startsWith("PAIR:")).toVector
    val pairAnoms: Vector[(String, Int)] = pairKeys.flatMap{ key =>
      val pair = key.stripPrefix("PAIR:")
      val Array(fi, fj) = pair.split(",")
      val parts = model(key).split(",")
      parts.head match {
        case "lin" =>
          val a = parts(1).toDouble; val b = parts(2).toDouble; val thr = parts(3).toDouble
          val xs = test.getValues(fi).getOrElse(Vector.empty[Double])
          val ys = test.getValues(fj).getOrElse(Vector.empty[Double])
          val n = math.min(xs.length, ys.length)
          (0 until n).toVector.collect{
            case i if math.abs(ys(i) - (a*xs(i) + b)) > thr => (s"$fi,$fj", i)
          }
        case "circle" =>
          val radius = parts(1).toDouble
          val pts = test.getValues(fi).getOrElse(Vector.empty[Double])
            .zip(test.getValues(fj).getOrElse(Vector.empty[Double]))
            .map{ case (x,y) => new Point(x,y) }.toVector
          if (pts.isEmpty) Vector.empty
          else {
            val sums = sumSqrDistances(pts)
            val centerIdx = argmin(sums)
            val center = pts(centerIdx)
            pts.zipWithIndex.collect{
              case (p,i) if dist(center, p) > radius => (s"$fi,$fj", i)
            }
          }
        case _ => Vector.empty
      }
    }

    val singleKeys = model.keys.filter(_.startsWith("SINGLE:")).toVector
    val singleAnoms: Vector[(String, Int)] = singleKeys.flatMap{ key =>
      val f = key.stripPrefix("SINGLE:")
      val Array(_, thrStr) = model(key).split(",")
      val thr = thrStr.toDouble
      val col = test.getValues(f).getOrElse(Vector.empty[Double])
      val m = mu(col); val s = stddev(col)
      val zs = if (s == 0.0) col.map(_ => 0.0) else col.map(x => math.abs((x - m)/s))
      zs.zipWithIndex.collect{ case (z, i) if z > thr => (f, i) }
    }

    pairAnoms ++ singleAnoms
  }
}
