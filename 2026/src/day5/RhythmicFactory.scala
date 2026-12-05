package day5
import scala.io.Source
import scala.collection.mutable.{HashSet, Stack}

object RhythmicFactory extends App {
  val s = Source.fromFile("src/day5/input.txt")
  val line = try s.getLines().next() finally s.close()
  
  val buttons = line.split(" ")
  
  def append(value: String, appendee: String): String = {
    if (value == "0") {
      return appendee
    }
    value + appendee
  }
  
  def multiply(value: String, multiplier: String) = {
    (value.toInt * multiplier.toInt).toString()
  }
  
  def divide(value: String, divisor: String) = {
    (value.toInt / divisor.toInt).toString()
  }
  
  def replace(value: String, first: String, second: String) = {
    value.replaceAll(first, second)
  }
  
  def octal(value: String) = {
    value.toInt.toOctalString
  }
  
  def backspace(value: String): String = {
    if (value.size == 1) {
      return "0"
    }
    value.dropRight(1)
  }
  
  def pressButton(value: String, button: String): String = {
    if (button == "[oct]") {
      return octal(value)
    }
    if (button == "[bksp]") {
      return backspace(value)
    }
    if (button(2) == '-') {
      return replace(value, button(1).toString(), button(4).toString())
    }
    if (button(1) == '/') {
      return divide(value, button(2).toString())
    }
    if (button(1) == '*') {
      return multiply(value, button(2).toString())
    }
    append(value, button(1).toString())
  }
  
  val numbers = HashSet[String]()
  
  def simulate1(value: String, presses: Int): Unit = {    
    numbers(value) = true
    if (presses == 3) {
      return
    }
    
    for (button <- buttons) {
      simulate1(pressButton(value, button), presses + 1 )
    }
  }
  
  def simulate2() = {
    val stack = Stack[(String, Int)]()
    stack.push(("0", 0))
    while (stack.nonEmpty) {
      val (value, i) = stack.top
      if (i < buttons.size) {
        numbers(value) = true
        // Change the index at the top
        stack.pop()
        stack.push((value, i + 1))
        // Push next
        val next = pressButton(value, buttons(i))
        if (next.size <= 4 && !numbers(next)) {
          stack.push((next, 0))
        }
      } else {
        stack.pop()
      }
    }
  }
  
  val start = "0"
  simulate1(start, 0)
  println(numbers.map( _.toInt ).sum)
  
  numbers.clear()
  
  simulate2()
  println(numbers.map( _.toInt ).sum)
}