package day7
import scala.io.Source
import scala.collection.mutable.{ HashMap }
import com.microsoft.z3.{ Context, RealExpr, RatNum, Status }

object LavaFlows extends App {
  val s = Source.fromFile("src/day7/input.txt")
  val lines = try s.getLines().toArray finally s.close()

  val locations = HashMap[String, (Int, Int)]()

  def findLocation(target: String): (Int, Int) = {
    if (locations.contains(target)) {
      return locations(target)
    }

    val line = lines.find(_.takeWhile(_ != ' ') == target).get

    val rest = line.dropWhile(_ != ' ').drop(4)
    val instruction = rest(0)

    val location = instruction match {
      case 'a' => {
        val coords = rest.drop(3)
        val (x, y) = coords.splitAt(coords.indexOf(","))
        (x.toInt, y.drop(1).toInt)
      }
      case 'b' => {
        val targets = rest.drop(8).split(" and ")
        val (firstX, firstY) = findLocation(targets(0))
        val (secondX, secondY) = findLocation(targets(1))
        ((firstX + secondX) / 2, (firstY + secondY) / 2)
      }
      case '+' | '-' => {
        val diffs = rest.takeWhile(_ != ' ')
        val (diffX, diffY) = diffs.splitAt(diffs.indexOf(","))
        val nextTarget = rest.dropWhile(_ != ' ').drop(6)
        val (nextX, nextY) = findLocation(nextTarget)
        (nextX + diffX.toInt, nextY + diffY.drop(1).toInt)
      }
    }

    locations(target) = location
    location
  }

  println(findLocation("SHOVEL"))
  
  val ctx = new Context()
  val solver = ctx.mkSolver()
  
  val variables = HashMap[String, RealExpr]()
  val doubles = HashMap[Double, RealExpr](2.0 -> ctx.mkReal(2))
  
  def checkVariables(target: String) = {
    val targetX = s"$target-X"
    val targetY = s"$target-Y"
    if (!variables.contains(targetX)) {
      variables(targetX) = ctx.mkRealConst(targetX)
      variables(targetY) = ctx.mkRealConst(targetY)
    }
  }
  
  def checkDoubles(d: Double) = {
    if (!doubles.contains(d)) {
      doubles(d) = ctx.mkReal(d.toString())
    }
  }
  
  def setVariables(target: String, x: Double, y: Double) = {
    checkVariables(target)
    checkDoubles(x)
    checkDoubles(y)
    
    val xEq = ctx.mkEq(variables(s"$target-X"), doubles(x))
    val yEq = ctx.mkEq(variables(s"$target-Y"), doubles(y))
    solver.add(xEq, yEq)
  }
  
  def setVariables(target: String, x: RealExpr, y: RealExpr) = {
    checkVariables(target)
    
    val xEq = ctx.mkEq(variables(s"$target-X"), x)
    val yEq = ctx.mkEq(variables(s"$target-Y"), y)
    solver.add(xEq, yEq)
  }
  
  def getVariables(target: String) = {
    checkVariables(target)
    (variables(s"$target-X"), variables(s"$target-Y"))
  }

  for (line <- lines) {
    val target = line.takeWhile(_ != ' ')
    
    val rest = line.dropWhile(_ != ' ').drop(4)
    val instruction = rest(0)
    instruction match {
      case 'a' => {
        val coords = rest.drop(3)
        val (x, y) = coords.splitAt(coords.indexOf(","))
        setVariables(target, x.toInt, y.drop(1).toInt)
      }
      case 'b' => {
        val targets = rest.drop(8).split(" and ")
        val (firstX, firstY) = getVariables(targets(0))
        val (secondX, secondY) = getVariables(targets(1))
        val xSum = ctx.mkAdd(firstX, secondX).asInstanceOf[RealExpr]
        val xResult = ctx.mkDiv(xSum, doubles(2)).asInstanceOf[RealExpr]
        val ySum = ctx.mkAdd(firstY, secondY).asInstanceOf[RealExpr]
        val yResult = ctx.mkDiv(ySum, doubles(2)).asInstanceOf[RealExpr]
        setVariables(target, xResult, yResult)
      }
      case '+' | '-' => {
        val diffs = rest.takeWhile(_ != ' ')
        val (diffX, diffY) = diffs.splitAt(diffs.indexOf(","))
        val diffIntX = diffX.toInt
        val diffIntY = diffY.drop(1).toInt
        checkDoubles(diffIntX)
        checkDoubles(diffIntY)
        val nextTarget = rest.dropWhile(_ != ' ').drop(6)
        val (nextX, nextY) = getVariables(nextTarget)
        val xSum = ctx.mkAdd(nextX, doubles(diffIntX)).asInstanceOf[RealExpr]
        val ySum = ctx.mkAdd(nextY, doubles(diffIntY)).asInstanceOf[RealExpr]
        setVariables(target, xSum, ySum)
      }
    }
  }
  
  var status = solver.check()
  
  while (status == Status.SATISFIABLE) {
    val model = solver.getModel()
    val xNum = model.evaluate(variables("X-X"), true).asInstanceOf[RatNum]
    val x = xNum.getBigIntNumerator().doubleValue() / xNum.getBigIntDenominator().doubleValue()
    val yNum = model.evaluate(variables("X-Y"), true).asInstanceOf[RatNum]
    val y = yNum.getBigIntNumerator().doubleValue() / yNum.getBigIntDenominator().doubleValue()
    println(x.toInt, y.toInt)
    // These are to check multiple possible values (happens if not using doubles)
    checkDoubles(x)
    checkDoubles(y)
    val xNeq = ctx.mkDistinct(variables("X-X"), doubles(x))
    val yNeq = ctx.mkDistinct(variables("X-Y"), doubles(y))
    solver.add(xNeq, yNeq)
    status = solver.check()
  }
}