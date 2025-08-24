class Line(ps: Array[Point]) {
  // Linear regression y = a*x + b learned from given points
  private val xs: Array[Double] = ps.map(_.x)
  private val ys: Array[Double] = ps.map(_.y)

  // slope
  val a: Double = {
    val n = xs.length.toDouble
    val mx = xs.sum / n
    val my = ys.sum / n
    val num = xs.indices.map(i => (xs(i) - mx) * (ys(i) - my)).sum / n
    val den = xs.indices.map(i => { val dx = xs(i) - mx; dx*dx }).sum / n
    if (den == 0.0) 0.0 else num / den
  }

  // intercept
  val b: Double = {
    val n = xs.length.toDouble
    val mx = xs.sum / n
    val my = ys.sum / n
    my - a*mx
  }

  // prediction
  def f(x: Double): Double = a*x + b

  // vertical absolute distance from regression line
  def dist(p: Point): Double = math.abs(p.y - f(p.x))
}
