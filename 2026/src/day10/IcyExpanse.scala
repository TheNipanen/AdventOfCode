package day10
import scala.io.Source
import scala.collection.mutable.{ HashMap, PriorityQueue, Queue }

object IcyExpanse extends App {
  val s = Source.fromFile("src/day10/input.txt")
  val lines = try s.getLines().toArray finally s.close()
  
  def splitLines(remaining: Array[String]): Array[Array[String]] = {
    val (head, tail) = remaining.span( _ != "" )
    head +: (if (tail.isEmpty) Array() else splitLines(tail.tail))
  }
  val regions = splitLines(lines)
  
  def isValid(region: Array[String], x: Int, y: Int) = {
    y >= 0 && y < region.size && x >= 0 && x < region(y).size && region(y)(x) != '#'
  }
  
  def neighbors(region: Array[String], x: Int, y: Int): Vector[(Int, Int)] = {
    Vector((x, y - 1), (x, y + 1), (x - 1, y), (x + 1, y))
      .filter( { case (x, y) => isValid(region, x, y) } )
  }
  
  def neighbors(region: Array[String], robots: Vector[(Int, Int)]): Vector[Vector[(Int, Int)]] = {
    Vector((0, -1), (0, 1), (-1, 0), (1, 0)).map( { case (dirX, dirY) => {
      robots.map( { case (x, y) => {
        val (destX, destY) = (x + dirX, y + dirY)
        if (isValid(region, destX, destY)) (destX, destY)
        else (x, y)
      } } )
    } } ).filter( _ != robots )
  }
  
  def getRobots(region: Array[String]) = {
    region.zipWithIndex.filter( _._1.contains('@') ).flatMap( { case (row, y) => {
      row.zipWithIndex.filter( _._1 == '@' ).map( pair => (pair._2, y) )
    } } ).toVector
  }
  def getShelters(region: Array[String]) = {
    region.zipWithIndex.filter( _._1.contains('S') ).flatMap( { case (row, y) => {
      row.zipWithIndex.filter( _._1 == 'S' ).map( pair => (pair._2, y) )
    } } ).toVector
  }
  
  def bfs(region: Array[String], start: (Int, Int)) = {
    val dist = HashMap[(Int, Int), Int](start -> 0)
    val q = Queue[(Int, Int)](start)
    
    while (q.nonEmpty) {
      val position = q.dequeue()
      for (n <- neighbors(region, position._1, position._2)) {
        if (!dist.contains(n)) {
          dist(n) = dist(position) + 1
          q.enqueue(n)
        }
      }
    }
    
    dist
  }
  
  def bfsRegion(region: Array[String]) = {
    val robots = getRobots(region)
    val shelters = getShelters(region)
    
    var dists = 0
    
    for (robot <- robots) {
      val dist = bfs(region, robot)
      val shelter = shelters.filter( dist.contains(_) )(0)
      dists += dist(shelter)
    }
    
    dists
  }
  
  def bfsRegion2(region: Array[String]) = {
    val shelters = getShelters(region)
    
    val dist = HashMap[(Int, Int), Int]()
    
    for (shelter <- shelters) {
      val d = bfs(region, shelter)
      dist ++= d
    }
    
    dist
  }
  
  var multiplied = 1L
  for (region <- regions) {
    multiplied *= bfsRegion(region).toLong
  }
  
  println(multiplied)
  
  def aStar(region: Array[String], dist: HashMap[(Int, Int), Int]): Int = {
    val robots = getRobots(region)
    val shelters = getShelters(region)
    
    val q = PriorityQueue[(Int, Vector[(Int, Int)])]()(Ordering.by(-_._1)) // Min priority queue with the priority value as key (cost so far + lower bound for remaining cost)
    val min = HashMap[Vector[(Int, Int)], Int]() // HashMap containing the known minimum distance from the start node for each node
    val cost = 1 // The cost of moving from one state to another. It is always one.

    def m(position: Vector[(Int, Int)]): Int = {
      if (min.contains(position)) min(position)
      else Int.MaxValue
    }
    
    var best = Int.MaxValue // The cost of the optimal path
    var goalState = robots // The eventual goal state
    
    /** 
     *  Returns the max manhattan distance between robots and their shelters.
     *  Used by the heuristic function. 
     */
    def distance(cPos: Vector[(Int, Int)]) = {
      cPos.map( dist(_) ).max
    }
    
    min(robots) = 0
    q.enqueue((distance(robots), robots))
    var found = false
    while (q.nonEmpty && !found) {
      val (f, positions) = q.dequeue()
      if (best < f) found = true
      else {
        for (nPositions <- neighbors(region, positions)) {
          val newCost = m(positions) + cost
          if (newCost < m(nPositions)) {
            min(nPositions) = newCost
            if (nPositions == shelters) {
              val newBest = min(nPositions)
              if (newBest < best) {
                best = newBest
                goalState = nPositions
              }
            } else {
              q.enqueue((min(nPositions) + distance(nPositions), nPositions))
            }
          }
        }
      }
    }
    
    if (goalState == robots) {
      println("Error, goal not reachable")
      return -1
    }
    
    best
  }
  
  multiplied = 1L
  for (region <- regions) {
    val dist = bfsRegion2(region)
    multiplied *= aStar(region, dist).toLong
  }
  
  println(multiplied)
}