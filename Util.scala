import scala.math._

object Util {
  // ---------- Basic statistics (pure FP) ----------
  def mu(xs: Vector[Double]): Double =
    if (xs.isEmpty) 0.0 else xs.sum / xs.length

  // population variance (divide by N)
  def variance(xs: Vector[Double]): Double = {
    if (xs.isEmpty) 0.0
    else {
      val m = mu(xs)
      xs.foldLeft(0.0){ (acc, x) => val d = x - m; acc + d*d } / xs.length
    }
  }

  def stddev(xs: Vector[Double]): Double = sqrt(variance(xs))

  def zscore(xs: Vector[Double], x: Double): Double = {
    val s = stddev(xs)
    if (s == 0.0) 0.0 else (x - mu(xs)) / s
  }

  def cov(xs: Vector[Double], ys: Vector[Double]): Double = {
    require(xs.length == ys.length, "Vectors must have equal length")
    if (xs.isEmpty) 0.0
    else {
      val mx = mu(xs)
      val my = mu(ys)
      xs.indices.foldLeft(0.0){ (acc, i) => acc + (xs(i)-mx)*(ys(i)-my) } / xs.length
    }
  }

  def pearson(xs: Vector[Double], ys: Vector[Double]): Double = {
    val sx = stddev(xs)
    val sy = stddev(ys)
    if (sx == 0.0 || sy == 0.0) 0.0 else cov(xs, ys) / (sx * sy)
  }

  // Euclidean distance between two points
  def dist(p1: Point, p2: Point): Double = {
    val dx = p1.x - p2.x; val dy = p1.y - p2.y
    sqrt(dx*dx + dy*dy)
  }

  // For each i, return the best j>i by absolute Pearson (triple of (fi, fj, corr))
  def bestCorrelations(features: Vector[String], series: Map[String, Vector[Double]]): Vector[(String, String, Double)] = {
    val n = features.length
    (0 until n-1).toVector.flatMap{ i =>
      val xi = series(features(i))
      val candidates = (i+1 until n).toVector.map{ j =>
        val yj = series(features(j))
        val r = math.abs(pearson(xi, yj))
        (features(i), features(j), r)
      }
      if (candidates.isEmpty) Vector.empty
      else Vector(candidates.maxBy(_._3))
    }
  }

  // Sums of squared distances for each point in a set (returned in same order)
  def sumSqrDistances(points: Vector[Point]): Vector[Double] = {
    val n = points.length
    (0 until n).toVector.map{ i =>
      (0 until n).toVector.filter(_ != i).foldLeft(0.0){ (acc, j) =>
        val d = dist(points(i), points(j)); acc + d*d
      }
    }
  }

  // Argmin of a non-empty numeric Vector (returns index)
  def argmin(xs: Vector[Double]): Int =
    xs.indices.minBy(xs)

  // Max with comparator for generic types (purely functional)
  def maxBy[A, B : Ordering](xs: Vector[A])(f: A => B): A =
    xs.reduceLeft{ (a, b) => if (implicitly[Ordering[B]].gteq(f(a), f(b))) a else b }
}
