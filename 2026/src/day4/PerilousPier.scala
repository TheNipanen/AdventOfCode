package day4
import scala.io.Source

object PerilousPier extends App {
  val s = Source.fromFile("src/day4/input.txt")
  val lines = try s.getLines().toArray finally s.close()
  
  val colors = "roygbv"
  
  def minGenerator(s: String): Int = {
    var length = 1
    while (length <= s.size) {
      val parts = s.grouped(length)
      var generator = parts.next()
      var invalid = false
      while (parts.hasNext && !invalid) {
        val part = parts.next()
        var i = 0
        while (i < part.size && !invalid) {
          if (part(i) != '?') {
            if (generator(i) != '?' && generator(i) != part(i)) {
              invalid = true
            }
            generator = generator.updated(i, part(i))
          }
          i += 1
        }
      }
      if (!invalid) {
        return length
      }
      length += 1
    }
    -1
  }
  
  var totalInstructions = 0
  
  for (line <- lines) {
    totalInstructions += minGenerator(line)
  }
  println(totalInstructions)
  
  val concatenated = lines.mkString("")
  println(minGenerator(concatenated))
}