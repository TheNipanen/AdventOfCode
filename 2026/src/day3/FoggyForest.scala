package day3
import scala.io.Source
import scala.collection.mutable.ArrayBuffer

object FoggyForest extends App {
  val s = Source.fromFile("src/day3/input.txt")
  val lines = try s.getLines().toArray finally s.close()
  
  var squares = 0
  var rotatedSquares = 0
  
  def rotations(x: Int, y: Int, squareSide: Int) = {
    val result = ArrayBuffer[Vector[(Int, Int)]]()
    var rotationDistance = 0
    while (x + rotationDistance < x + squareSide) {
      val rotation = Vector(
        (x + rotationDistance, y),
        (x + squareSide, y + rotationDistance),
        (x, y + squareSide - rotationDistance),
        (x + squareSide - rotationDistance, y + squareSide)
      )
      result += rotation
      rotationDistance += 1
    }
    result.toArray
  }
  
  var squareSide = 1
  while (squareSide < lines.size) {
    var y = 0
    while (y + squareSide < lines.size) {
      var x = 0
      while (x + squareSide < lines.size) { // Assume square grid
        val cornersSquare =
          Vector(
            (x, y), (x + squareSide, y), (x, y + squareSide), (x + squareSide, y + squareSide)
          ) 
        if (
          cornersSquare.forall( { case (xCoord, yCoord) => lines(yCoord)(xCoord) == '#' } )
        ) {
          squares += 1
        }
        
        val rotationSquares = rotations(x, y, squareSide)
        rotatedSquares += rotationSquares.count( _.forall( { case (xCoord, yCoord) => lines(yCoord)(xCoord) == '#' } ) )
        x += 1
      }
      y += 1
    }
    squareSide += 1
  }
  
  println(squares)
  println(rotatedSquares)
}