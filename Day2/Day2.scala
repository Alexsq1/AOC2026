import scala.io.Source

def main() : Unit = 
    val input = readInput()
    val realInput = charToInt(input)
    println(problem1(realInput))
    println(problem2(realInput))

def readInput(): List[Char] = 
    val source = Source.fromFile("input.txt")
    try{
        source.getLines().next().toList
    } finally{
        source.close()
    }

def charToInt(xs: List[Char]): List[Int] =
    xs match {
        case Nil => Nil
        case 'r' :: (y: List[Char]) => 0 :: charToInt(y)
        case 'o' :: (y: List[Char]) => 1 :: charToInt(y)
        case 'y' :: (y: List[Char]) => 2 :: charToInt(y)
        case 'g' :: (y: List[Char]) => 3 :: charToInt(y)
        case 'b' :: (y: List[Char]) => 4 :: charToInt(y)
        case 'v' :: (y: List[Char]) => 5 :: charToInt(y)
        case _ => Nil
    }


def problem1(xs: List[Int]) : Int = 
    val nxs = 0 :: xs
    return sumDiffs(nxs).sum

def sumDiffs(xs: List[Int]): List[Int] =
    xs match {
        case x :: y :: xxs if y <= x => (y - x + 6) :: sumDiffs(y :: xxs)
        case x :: y :: xxs if y > x => (y - x) :: sumDiffs(y :: xxs)
        case _ => Nil
    }

def problem2(xs: List[Int]) : Int = 
    val maxList = maximise(0 , xs)
    return sumDiffs(maxList).sum

def diff(x: Int, y: Int): Int =
        if y <= x then (y - x + 6)
        else (y - x)

def maximise(x: Int, toIter: List[Int]): List[Int] = 
    toIter match{
        case Nil => List(x)
        case _ => 
                    val possibilities = toIter.distinct.map (i => (i, diff(x, i) ) ) 
                    val (maxV,_) = possibilities.maxBy( (_,j) => j )
                    return x :: maximise (maxV, delete(maxV , toIter))
    }

def delete(x: Int, xs: List[Int]): List[Int] = 
    xs match{
        case y :: xxs if y == x => xxs
        case y :: xxs if y != x => y :: delete(x, xxs)
        case _ => Nil
    }
