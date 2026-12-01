package day1
import scala.io.Source
import scala.collection.mutable.HashMap

object DustyShed extends App {
  val s = Source.fromFile("src/day1/input.txt")
  val lines = try s.getLines().toArray finally s.close()
  
  val counts = HashMap[String, Int]()
  for (line <- lines) {
    if (!counts.contains(line)) {
      counts(line) = 0
    }
    counts(line) += 1
  }
  
  val sorted = counts.toVector.sortBy( -_._2 )
  val threeLargest = sorted.take(3)
  val result = threeLargest.foldLeft(1)( _ * _._1.toInt )
  println(result)
  
  val threeSmallest = sorted.takeRight(3)
  val result2 = threeSmallest.foldLeft(1)( _ * _._1.toInt )
  println(result2)
}