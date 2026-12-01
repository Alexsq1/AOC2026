import scala.io.Source

def main() : Unit = 
    val input = readInput()
    //println(readInput())
    println(problem1(input))
    println(problem2(input))

def readInput(): List[Int] = 
    val source = Source.fromFile("input.txt")
    try{
        source.getLines().map(_.toInt).toList
    } finally{
        source.close()
    }

def problem1(xs: List[Int]) : Int = 
    val ys : List[(Int, Int)] = xs.distinct.map (i => (i, xs.count(_ == i) ) )
    val sorted = ys.sortBy( (a,b) => -b)
    val three = sorted.take(3).map( (a,_) => a )
    return three.product

def problem2(xs: List[Int]) : Int = 
    val ys : List[(Int, Int)] = xs.distinct.map (i => (i, xs.count(_ == i) ) )
    val sorted = ys.sortBy( (a,b) => b)
    val three = sorted.take(3).map( (a,_) => a )
    return three.product