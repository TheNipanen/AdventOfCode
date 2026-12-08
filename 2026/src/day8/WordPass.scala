package day8
import scala.io.Source
import scala.annotation.tailrec

object WordPass extends App {
  val s = Source.fromFile("src/day8/input.txt")
  val lines = try s.getLines().toArray finally s.close()
  
  val originalSeed = lines(0).dropWhile( _ != ' ' ).drop(1)
  var originalSeedLength = originalSeed.size.toLong
  var seed = originalSeed
  val passwordStart = lines(1).dropWhile( _ != ':' ).drop(2).toInt
  val passwordLength = lines(2).dropWhile( _ != ':' ).drop(2).toInt
  var step = 1
  
  while (seed.size < passwordStart + passwordLength - 1) {
    val copyStart = step - 1
    val copyEnd = copyStart + step
    val copyLetters = seed.substring(copyStart, copyEnd)
    seed += copyLetters.reverse
    step += 1
  }
  
  val password = seed.substring(passwordStart - 1, passwordStart - 1 + passwordLength)
  println(password)
  
  val newPasswordStart = passwordStart.toLong + 100000000000000L
  var requiredStep = 0L
  while (originalSeedLength < newPasswordStart - 1 + passwordLength.toLong) {
    requiredStep += 1L
    originalSeedLength += requiredStep
  }
  
  @tailrec
  def retrievePasswordLetter(i: Long, step: Long, seedLength: Long): Char = {
    if (seed.size.toLong > i) {
      return seed(i.toInt)
    }
    
    val cutPoint = seedLength - step
    
    if (i < cutPoint) {
      return retrievePasswordLetter(i, step - 1, cutPoint)
    } else {
      val inStep = i - cutPoint
      val newI = step - 1 + step - inStep - 1
      return retrievePasswordLetter(newI, step - 1, cutPoint)
    }
  }
  
  var newPassword = ""
  for (i <- newPasswordStart - 1L until newPasswordStart - 1 + passwordLength) {
    newPassword += retrievePasswordLetter(i, requiredStep, originalSeedLength)
  }
  println(newPassword)
}