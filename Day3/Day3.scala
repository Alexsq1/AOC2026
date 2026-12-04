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
    val possibleSquares =
        for i <- 0 until rows(xs)
            j <- 0 until cols(xs)
            d <- 1 until math.min(rows(xs) , cols(xs)) if i + d < rows(xs) && j + d < cols(xs)
            yield( List(
                access(xs, i, j),
                access(xs, i + d, j),
                access(xs, i, j + d),
                access(xs, i + d, j + d)
            ))

    val satisfy = possibleSquares.map( r => r.forall (_ == '#'))
    val rightSq = satisfy.filter(x => x)
    return rightSq.length

def access(xs: List[List[Char]], i: Int, j: Int): Char = 
    xs(i)(j)

def rows(xs: List[List[Char]]): Int = 
    xs.length

def cols(xs: List[List[Char]]): Int = 
    xs(0).length

def range(a: Int, b: Int, c: Int) : Boolean =
    a <= b && b < c

def problem2(xs: List[List[Char]]) : Int = 
    val possibleSquares =
        for i <- 0 until rows(xs)
            j <- 0 until cols(xs)
            di <- (-rows(xs)) until rows(xs) if 
                range(0 , i + di , rows(xs)) &&
                range(0 , j - di , cols(xs))
            dj <- 1 until cols(xs) - j if
                range(0, i + dj, rows(xs)) &&
                range(0, j + dj, cols(xs)) &&
                range(0, i + di + dj, rows(xs)) &&
                range(0, j - di + dj, cols(xs)) &&
                ((di < 0 && math.abs(di) <= math.abs(dj)) || (di > 0 && math.abs(di) < math.abs(dj)) || di == 0)
            yield( List(
                access(xs, i, j),
                access(xs, i + di, j + dj),
                access(xs, i + dj, j - di),
                access(xs, i + di + dj, j - di + dj)
            ))

    val satisfy = possibleSquares.map( r => r.forall (_ == '#'))
    val rightSq = satisfy.filter(x => x)
    return rightSq.length


//def accesses(xs: List[List[Char]]) : IndexedSeq[( List[Int] , List[Char])] = 
//    for i <- 0 until rows(xs)
//        j <- 0 until cols(xs)
//        di <- (-rows(xs)) until rows(xs) if 
//            range(0 , i + di , rows(xs)) &&
//            range(0 , j - di , cols(xs))
//        dj <- 1 until cols(xs) - j if
//            range(0, i + dj, rows(xs)) &&
//            range(0, j + dj, cols(xs)) &&
//            range(0, i + di + dj, rows(xs)) &&
//            range(0, j - di + dj, cols(xs)) &&
//            ((di < 0 && math.abs(di) <= math.abs(dj)) || (di > 0 && math.abs(di) < math.abs(dj)) || di == 0)
//        yield( List(i,j, di,dj), one(xs, i, j, di, dj))
//        
//
//
//def one(xs: List[List[Char]], i: Int, j: Int, di: Int, dj: Int) : (List[Char]) = 
//    List(
//        access(xs, i, j),
//        access(xs, i + di, j + dj),
//        access(xs, i + dj, j - di),
//        access(xs, i + di + dj, j - di + dj))