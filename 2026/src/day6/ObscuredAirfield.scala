package day6
import scala.io.Source
import scala.collection.mutable.{ ArrayBuffer, HashMap, HashSet }
import scala.math.abs

object ObscuredAirfield extends App {
  val s = Source.fromFile("src/day6/input.txt")
  val lines = try s.getLines().toArray finally s.close()
  
  val connections = HashMap[String, HashSet[String]]()
  
  def addConnection(first: String, second: String) = {
    if (!connections.contains(first)) {
      connections(first) = HashSet()
    }
    connections(first)(second) = true
    if (!connections.contains(second)) {
      connections(second) = HashSet()
    }
    connections(second)(first) = true
  }
  
  for (line <- lines) {
    val first = line.takeWhile( _ != '-' )
    val rest = line.dropWhile( _ != '-' ).drop(1).split(",")
    for (second <- rest) {
      addConnection(first, second)
    }
  }
  
  var corner = connections.find( _._2.size == 2 ).get
  val visited = HashSet[String]()
  val grid = ArrayBuffer[ArrayBuffer[String]]()
  var finished = false
  while (!finished) {
    grid += ArrayBuffer(corner._1)
    visited(corner._1) = true
    val isFirstRow = grid.size == 1
    val isLastRow = !isFirstRow && corner._2.size == 2
    var next = corner._2.find( id => !visited(id) && (isFirstRow || connections(id).count( visited(_) ) == 2) ).get
    while (((isFirstRow || isLastRow) && connections(next).size == 3) || connections(next).size == 4) {
      grid(grid.size - 1) += next
      visited(next) = true
      next = if (isFirstRow) {
        connections(next).find( id => !visited(id) && (connections(id).size == 3 || connections(id).size == 2) ).get
      } else {
        connections(next).find( id => !visited(id) && connections(id).count( visited(_) ) == 2 ).get
      }
    }
    grid(grid.size - 1) += next
    visited(next) = true
    finished = isLastRow
    if (!finished) {
      val nextCorner = corner._2.find( !visited(_) ).get
      corner = (nextCorner, connections(nextCorner))
    }
  }
  
  val middleRow = grid(grid.size / 2)
  val middleId = middleRow(middleRow.size / 2)
  println(middleId)
  
  def findCoords(id: String, rotation: Int) = {
    val y = grid.indexWhere( _.contains(id) )
    val x = grid(y).indexOf(id)
    val reverseY = grid.size - 1 - y
    val reverseX = grid(0).size - 1 - x
    rotation match {
      case 0 => (x, y)
      case 1 => (reverseY, x)
      case 2 => (reverseX, reverseY)
      case 3 => (y, reverseX)
      case 4 => (x, reverseY)
      case 5 => (y, x)
      case 6 => (reverseX, y)
      case 7 => (reverseY, reverseX)
    }
  }
  
  for (rotation <- 0 to 7) {
    val coords1 = findCoords("1", rotation)
    val coords2 = findCoords("2", rotation)
    val coords3 = findCoords("3", rotation)
    val example1 = (47, 30)
    val example2 = (29, 59)
    val example3 = (56, 35)
    if (
      coords1._1 - coords2._1 == example1._1 - example2._1 &&
      coords1._2 - coords2._2 == example1._2 - example2._2 &&
      coords1._1 - coords3._1 == example1._1 - example3._1 &&
      coords1._2 - coords3._2 == example1._2 - example3._2 &&
      coords2._1 - coords3._1 == example2._1 - example3._1 &&
      coords2._2 - coords3._2 == example2._2 - example3._2
    ) {
      val coordsTarget = findCoords("2026", rotation)
      val diffX = coords1._1 - example1._1
      val diffY = coords1._2 - example1._2
      val result = (coordsTarget._1 - diffX, coordsTarget._2 - diffY)
      println(result)
    }
  }
}