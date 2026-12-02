package day2
import scala.io.Source
import scala.collection.mutable.HashMap

object FulminatingFarmland extends App {
  val s = Source.fromFile("src/day2/input.txt")
  val lines = try s.getLines().toArray finally s.close()
  
  val program = lines(0)
  val possibleInstructions = "roygbv"
  val counts = HashMap[Char, Int]()
  
  var distance = 0
  
  def toAdd(dist: Int, instruction: Char) = {
    val index = possibleInstructions.indexOf(instruction)
    val current = dist % possibleInstructions.size
    (index - current + possibleInstructions.size - 1) % possibleInstructions.size + 1
  }
  
  for (instruction <- program) {
    distance += toAdd(distance, instruction)
    
    if (!counts.contains(instruction)) {
      counts(instruction) = 0
    }
    counts(instruction) += 1
  }
  println(distance)
  
  var rearrangedDistance = 0
  def color(c: Char) = {
    if (counts.contains(c)) toAdd(rearrangedDistance, c) + (counts(c) - 1) * 6 else 0
  }
  
  val reds = if (counts.contains('r')) counts('r') * 6 else 0
  rearrangedDistance += reds
  for (c <- possibleInstructions.tail.reverse) {
    rearrangedDistance += color(c)
  }
  println(rearrangedDistance)
}