package day9
import scala.io.Source
import scala.collection.mutable.{ ArrayBuffer, HashSet }

object PeacefulParlor extends App {
  val s = Source.fromFile("src/day9/input.txt")
  val lines = try s.getLines().toArray finally s.close()
  
  def printBoard() = {
    var y = 0
    while (y < lines.size) {
      println(lines(y))
      y += 1
    }
  }
  
  def neighbors(x: Int, y: Int) = {
    val result = ArrayBuffer[(Int, Int)]()
    
    val upY = y - 1
    if (upY >= 0 && Array('.', '|', 'F', '7').exists( _ == lines(upY)(x) )) {
      result += ((x, upY))
    }
    val downY = y + 1
    if (downY < lines.size && Array('.', '|', 'L', 'J').exists( _ == lines(downY)(x) )) {
      result += ((x, downY))
    }
    val leftX = x - 1
    if (leftX >= 0 && Array('.', '-', 'F', 'L').exists( _ == lines(y)(leftX) )) {
      result += ((leftX, y))
    }
    val rightX = x + 1
    if (rightX < lines(y).size && Array('.', '-', '7', 'J').exists( _ == lines(y)(rightX) )) {
      result += ((rightX, y))
    }
    result
  }
  
  def checkNeighbors(x: Int, y: Int, second: Boolean): Option[Char] = {
    if (lines(y)(x) != '.') {
      return None
    }
    
    var neigh = neighbors(x, y)
    val connected = neigh.filter( n => lines(n._2)(n._1) != '.' )
    if (neigh.size != 2) {
      neigh = if (!second || connected.size != 1) connected else  {
        neigh.filter( n => {
          lines(n._2)(n._1) != '.' || (lines(n._2)(n._1) == '.' && !wouldCauseBadLoop(x, y, n, connected(0)))
        } )
      }
      if (neigh.size != 2) {
        return None
      }
    }
    
    val upY = y - 1
    val downY = y + 1
    val leftX = x - 1
    val rightX = x + 1
    
    (neigh(0), neigh(1)) match {
      case ((`x`, `upY`), (`x`, `downY`)) => Some('|')
      case ((`leftX`, `y`), (`rightX`, `y`)) => Some('-')
      case ((`x`, `upY`), (`leftX`, `y`)) => Some('J')
      case ((`x`, `upY`), (`rightX`, `y`)) => Some('L')
      case ((`x`, `downY`), (`leftX`, `y`)) => Some('7')
      case ((`x`, `downY`), (`rightX`, `y`)) => Some('F')
    }
  }
  
  def printTime() = {
    var microSeconds = 0L
    var y = 0
    while (y < lines.size) {
      var x = 0
      while (x < lines(y).size) {
        val base = lines(y)(x) match {
          case '|' => 2L
          case '-' => 3L
          case 'F' => 5L
          case '7' => 7L
          case 'L' => 11L
          case 'J' => 13L
          case _ => 0L
        }
        val factor = 1L + y.toLong + x.toLong * 1000L
        microSeconds += base * factor
        x += 1
      }
      y += 1
    }
    microSeconds
  }
  
  val remaining = HashSet[(Int, Int)]()
  var y = 0
  while (y < lines.size) {
    var x = 0
    while (x < lines(y).size) {
      if (lines(y)(x) == '.') {
        remaining((x, y)) = true
      }
      x += 1
    }
    y += 1
  }
  
  def constraintPropagation(second: Boolean) = {
    var found = true
    while (found) {
      found = false
      for ((x, y) <- remaining) {
        val deducedChar = checkNeighbors(x, y, second)
        if (deducedChar.isDefined) {
          found = true
          lines(y) = lines(y).updated(x, deducedChar.get)
          remaining((x, y)) = false
        }
      }
    }
  }
  
  constraintPropagation(false)
  val firstMicroSeconds = printTime()
  println(firstMicroSeconds)
  
  def wouldCauseBadLoop(x: Int, y: Int, n: (Int, Int), connected: (Int, Int)): Boolean = {
    val startDir = diffTuple(connected, (x, y))
    isBadLoop((x, y), startDir, n)
  }
  
  def diffTuple(dest: (Int, Int), start: (Int, Int)) = {
    (dest._1 - start._1, dest._2 - start._2)
  }
  
  def sumTuple(first: (Int, Int), second: (Int, Int)) = {
    (first._1 + second._1, first._2 + second._2)
  }
  
  def isBadLoop(start: (Int, Int), startDir: (Int, Int), n: (Int, Int)): Boolean = {
    var current = start
    var dir = startDir
    val visited = HashSet(current)
    val toVisit = lines.map( _.count( _ != '#' ) ).sum
    var found = false
    while (!found) {
      val next = sumTuple(current, dir)
      if (visited(next)) {
        found = true
      }
      val nextDir = lines(next._2)(next._1) match {
        case '.' => {found = true; (0,0)}
        case '|' => dir
        case '-' => dir
        case 'F' => {
          dir match {
            case (-1, 0) => (0, 1)
            case (0, -1) => (1, 0)
            case _ => throw new Error("bad dir")
          }
        }
        case '7' => {
          dir match {
            case (1, 0) => (0, 1)
            case (0, -1) => (-1, 0)
            case _ => throw new Error("bad dir")
          }
        }
        case 'L' => {
          dir match {
            case (0, 1) => (1, 0)
            case (-1, 0) => (0, -1)
            case _ => throw new Error("bad dir")
          }
        }
        case 'J' => {
          dir match {
            case (0, 1) => (-1, 0)
            case (1, 0) => (0, -1)
            case _ => throw new Error("bad dir")
          }
        }
      }
      visited(next) = true
      current = next
      dir = nextDir
    }
    visited.size < toVisit && current == n
  }
  
  constraintPropagation(true)
  val secondMicroSeconds = printTime()
  println(secondMicroSeconds)
}