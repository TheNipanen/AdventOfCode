package day11
import scala.io.Source
import scala.collection.mutable.{ ArrayBuffer }

object SprawlingWarehouse extends App {
  val s = Source.fromFile("src/day11/input.txt")
  val lines = try s.getLines().toArray finally s.close()
  
  var acc = 2026L
  for (line <- lines) {
    val ins = line.split(" ")
    val next = if (ins(2) == "acc") {
        acc + ins(4).toLong
      } else {
        ins(2).toLong - acc
      }
    val condition = ins.size < 6 || (ins(7) == ">" && acc > ins(8).toLong) || (ins(7) == "<" && acc < ins(8).toLong)
    if (condition) {
      acc = next
    }
  }
  println(acc)
  
  var ranges = Vector((2026L, 2026L))
  for (line <- lines.reverse) {
    val ins = line.split(" ")
    val nextRanges = ArrayBuffer[(Long, Long)]()
    for ((start, end) <- ranges) {
      val next = if (ins(2) == "acc") {
          val x = ins(4).toLong
          (start - x, end - x)
        } else {
          val x = ins(2).toLong
          (x - end, x - start)
        }
      if (ins.size < 6) {
        nextRanges += next
      } else {
        val cut = ins(8).toLong
        if (ins(7) == ">") {
          if (next._2 > cut) nextRanges += ((next._1 max cut + 1L, next._2))
          if (start <= cut) nextRanges += ((start, end min cut))
        } else {
          if (next._1 < cut) nextRanges += ((next._1, next._2 min cut - 1L))
          if (end >= cut) nextRanges += ((start max cut, end))
        }
      }
    }
    
    // Merge overlaps
    ranges = nextRanges.toVector.sortBy( _._1 )
    val result = ArrayBuffer(ranges(0))
    for (i <- 1 until ranges.size) {
      val last = result(result.size - 1)
      val curr = ranges(i)
      if (curr._1 <= last._2 + 1L) {
        result(result.size - 1) = (last._1, last._2 max curr._2)
      } else {
        result += curr
      }
    }
    ranges = result.toVector
  }
  
  val count = ranges.map( pair => pair._2 - pair._1 + 1L ).sum
  println(count)
}