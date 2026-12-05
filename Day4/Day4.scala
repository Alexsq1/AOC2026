import scala.io.Source

def main() : Unit = 
    val input = readInput()
    //println(input)
    println(problem1(input))
    println(problem2(input))

def readInput(): List[List[Char]] = 
    val source = Source.fromFile("input.txt")
    try{
        source.getLines().toList.map(_.toList)
    } finally{
        source.close()
    }

def problem1(xs: List[List[Char]]) : Int = 
    return xs.map(s => fixPoint(1, s)).sum

def fixPoint(n: Int, s: List[Char]): Int = 
    val strs = zipper(n, s)
    strs.forall( q => matches(q)) match
    {
        case true => n
        case _ => fixPoint(n + 1, s)
    }

def zipper(n: Int, s: List[Char]) : List[List[Char]] = 
    val indices = s.zipWithIndex.toList
    val properList = 
        for i <- 0 until n 
            yield (indices.filter( (c, p) => p % n == i ))
    val els = properList.toList.map( xs => xs.map( (e,_) => e) )
    return els


def matches(s: List[Char]) : Boolean =
    val colors = s.filter(_ != '?')
    return colors.distinct.length <= 1


def problem2(xs: List[List[Char]]) : Int = 
    val newXS = xs.flatten
    return fixPoint(1, newXS)