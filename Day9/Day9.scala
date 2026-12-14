import scala.io.Source

def main() : Unit = 
    val input = readInput()
    //println(input)
    //println(fillPossibles(input))
    //println(problem1(input))
    println(problem2(input))
    //println(closedLoop(input))

def readInput(): List[List[Char]] = 
    val source = Source.fromFile("input.txt")
    try{
        source.getLines().toList.map(_.toList)
    } finally{
        source.close()
    }

def problem1(s: List[List[Char]]) : Long = 
    val finalCircuit = fixpoint(s)
    println(finalCircuit)
    return cost(finalCircuit)

def fixpoint(s: List[List[Char]]) : List[List[Char]] = 
    val newXs = fillPossibles(s)
    if numDots(s) == numDots(newXs)
    then newXs
    else fixpoint(newXs)

//def fixN(n: Int, xs: List[List[Char]]) : List[List[Char]] = 
//    n match{
//        case 0 => xs
//        case _ => fixN(n - 1, fillPossibles(xs))
//    }

def fillPossibles(s: List[List[Char]]) : List[List[Char]] =

    val numberedChars = s.zipWithIndex.map ((xs,n) => (xs.zipWithIndex, n)).map((r, i) => r.map((c,j) => (i,j,c)) )
    numberedChars.map(r => r.map((i, j, c) => uniqOption(s, i, j)))

def subst(s: List[List[Char]], i: Int, j: Int, c: Char) : List[List[Char]] =

    val numberedChars = zipWithIndex2D(s)
    numberedChars.map(r => r.map((ip, jp, cp) => 
                                                if ip == i && jp == j
                                                then c
                                                else cp))

// if has a unique option, returns the new char, otherwise returns the previous character
def uniqOption(s: List[List[Char]], i: Int, j: Int) : Char =

    if access(s, i, j) != '.'
    then access(s, i, j)
    else

        val (upx, upy) = (i - 1, j)
        val (downx, downy) = (i + 1, j)
        val (rightx, righty) = (i, j + 1)
        val (leftx, lefty) = (i, j - 1)

        val upFixed = "|7F".contains(access(s, upx, upy))
        val downFixed = "|LJ".contains(access(s, downx, downy))
        val leftFixed = "-FL".contains(access(s, leftx, lefty))
        val rightFixed = "-7J".contains(access(s, rightx, righty))

        val upPossible = access(s, upx, upy) == '.'
        val downPossible = access(s, downx, downy) == '.'
        val leftPossible = access(s, leftx, lefty) == '.'
        val rightPossible = access(s, rightx, righty) == '.'

        val numFixed = boolCount(List(upFixed , downFixed , leftFixed , rightFixed))
        val numPossible = boolCount(List(upPossible , downPossible , leftPossible , rightPossible))

        if numFixed == 2
        then superMatch(upFixed, downFixed, leftFixed, rightFixed)
        else if numFixed + numPossible == 2 then
                superMatch(upFixed || upPossible, downFixed || downPossible, 
                leftFixed || leftPossible, rightFixed || rightPossible) 
        else access(s, i, j)


def superMatch(up: Boolean, down: Boolean, left: Boolean, rigth: Boolean) : Char =
    (up, down, left, rigth) match{
        case (true, true, false, false) => '|'
        case (true, false, true, false) => 'J'
        case (true, false, false, true) => 'L'
        case (false, true, true, false) => '7'
        case (false, true, false, true) => 'F'
        case (false, false, true, true) => '-'
        case _ => '.'
    }

def access(s: List[List[Char]], i: Int, j: Int): Char = 
    if range(0, i, rows(s)) && range(0, j, cols(s))
    then s(i)(j)
    else '#'

def rows(s: List[List[Char]]): Int = 
    s.length

def cols(s: List[List[Char]]): Int = 
    s(0).length

def range(a: Int, b: Int, c: Int) : Boolean =
    a <= b && b < c

def numDots(s: List[List[Char]]) : Int =

    val gr = for i <- 0 until rows(s)
                j <- 0 until cols(s)
                yield (access(s, i, j))

    return gr.filter(_== '.').length

def cost(s: List[List[Char]]) : Long =

    def char(c: Char) : Long = 
        c match{
            case '|' => 2
            case '-' => 3
            case 'F' => 5
            case '7' => 7
            case 'L' => 11
            case 'J' => 13
            case _ => 0
        }
    
    val gr = for i <- 0 until rows(s)
                j <- 0 until cols(s)
                yield ((1 + i + 1000 * j) * char(access(s, i, j)))
    return gr.sum

def boolCount(s: List[Boolean]) : Int =

    s.foldLeft(0)((acc, b) => if b then (1+acc) else acc)

def problem2(s: List[List[Char]]) : Long = 

    val mediumCircuit = fixpoint(s)
    val (b, finalCircuit) = bfs(mediumCircuit)
    //println(finalCircuit)
    if !b 
    then -1
    else cost(finalCircuit)

def zipWithIndex2D (s: List[List[Char]]) : List[List[(Int, Int, Char)]] = 
    s.zipWithIndex.map ((xs,n) => (xs.zipWithIndex, n)).map((r, i) => r.map((c,j) => (i,j,c)) )

def closedLoop(s: List[List[Char]]) : Boolean = 

    def trav(s: List[List[Char]], v: Set[(Int, Int)], i: Int, j: Int) : Set[(Int, Int)] = 
        if v.contains(i, j)
        then v
        else
            val newV = v + ((i, j))
            access(s, i, j) match{
                case '|' => trav(s, newV, i - 1, j).union(trav(s, newV, i + 1, j))
                case '-' => trav(s, newV, i, j - 1).union(trav(s, newV, i, j + 1))
                case 'F' => trav(s, newV, i + 1, j).union(trav(s, newV, i, j + 1))
                case '7' => trav(s, newV, i + 1, j).union(trav(s, newV, i, j - 1))
                case 'L' => trav(s, newV, i - 1, j).union(trav(s, newV, i, j + 1))
                case 'J' => trav(s, newV, i - 1, j).union(trav(s, newV, i, j - 1))
                case _ => v
            }

    val dots = rows(s) * cols(s) - s.map(r => r.filter(i => i == '#').length).sum
    val sq = trav(s, Set(), 0, 1)
    return sq.size == dots

def possible(s: List[List[Char]]) : Boolean =
    val ns = zipWithIndex2D(s)
    //val dots = ns.map(r => r.filter( (i,j,c) => ) )
    return ns.forall(r => r.forall((i, j, c) => c != '.' || numAdjs(s, i, j) >= 2))
 
def numAdjs(s: List[List[Char]], i: Int, j: Int) : Int =
    return possiblePieces(s, i, j).length

def possiblePieces(s: List[List[Char]], i: Int, j: Int) : List[Char] =

    if access(s, i, j) != '.'
    then Nil
    else

        val (upx, upy) = (i - 1, j)
        val (downx, downy) = (i + 1, j)
        val (rightx, righty) = (i, j + 1)
        val (leftx, lefty) = (i, j - 1)

        val upFixed = "|7F".contains(access(s, upx, upy))
        val downFixed = "|LJ".contains(access(s, downx, downy))
        val leftFixed = "-FL".contains(access(s, leftx, lefty))
        val rightFixed = "-7J".contains(access(s, rightx, righty))

        val upPossible = access(s, upx, upy) == '.'
        val downPossible = access(s, downx, downy) == '.'
        val leftPossible = access(s, leftx, lefty) == '.'
        val rightPossible = access(s, rightx, righty) == '.'


        val numFixed = boolCount(List(upFixed , downFixed , leftFixed , rightFixed))
        val numPossible = boolCount(List(upPossible , downPossible , leftPossible , rightPossible))


        return superMatch2( upFixed, downFixed, leftFixed, rightFixed,
                            upPossible, downPossible, leftPossible, rightPossible)

        //then superMatch(upFixed, downFixed, leftFixed, rightFixed)
        //else if numFixed + numPossible == 2 then
        //else access(s, i, j)


// assumes it is used when the piece has 3-4 adjacent nodes
def superMatch2(upF: Boolean, downF: Boolean, leftF: Boolean, rigthF: Boolean,
                upP: Boolean, downP: Boolean, leftP: Boolean, rightP: Boolean) : List[Char] =
    (upF, downF, leftF, rigthF) match{
        case (true, false, false, false) => 
            List(
                superMatch(true, downP, false, false),
                superMatch(true, false, leftP, false),
                superMatch(true, false, false, rightP)).filter(_ != '.')

        case (false, true, false, false) => 
            List(
                superMatch(upP, true, false, false),
                superMatch(false, true, leftP, false),
                superMatch(false, true, false, rightP)).filter(_ != '.')
        
        case (false, false, true, false) => 
            List(
                superMatch(upP, false, true, false),
                superMatch(false, downP, true, false),
                superMatch(false, false, true, rightP)).filter(_ != '.')

        case (false, false, false, true) => 
            List(
                superMatch(upP, false, false, true),
                superMatch(false, downP, false, true),
                superMatch(false, false, leftP, true)).filter(_ != '.')

        case (false, false, false, false) => 
            List(
                superMatch(upP, downP, false, false),
                superMatch(upP, false, leftP, false),
                superMatch(upP, false, false, rightP),
                superMatch(false, downP, leftP, false),
                superMatch(false, downP, false, rightP),
                superMatch(false, false, leftP, rightP)).filter(_ != '.')

        case _ => Nil
    }

    
def promisingNode(s: List[List[Char]]) : Option[(Int, Int)] =
    val numbered = zipWithIndex2D(s)
    val newXs = numbered.flatMap(r => r.filter((i, j, c) => c == '.'))
    val mappedPieces = newXs.map( (i, j, c) => (i, j, possiblePieces(s, i, j) ))
    val options = mappedPieces.sortBy((_, _, opts) => opts.length)
    //val promN = mappedPieces.filter((_, _, c) => c.length == 3)
    options match{
        case (i, j, _) :: _ => Some(i, j)
        case Nil => None
    }

def bfs(s: List[List[Char]]) : (Boolean, List[List[Char]]) =
    if numDots(s) == 0
    then (closedLoop(s), s)
    else
        val pm = promisingNode(s)
        //println(s"Promising node: $pm")
        pm match{
            case Some (pmx, pmy) =>
                val options: List[Char] = possiblePieces(s, pmx, pmy).distinct
                return bfsMult(s, pmx, pmy, options)
            case None => (false, s)
        }

def bfsMult(s: List[List[Char]], i: Int, j: Int, p: List[Char]) : (Boolean, List[List[Char]]) =

    //println(s"BFSMULT ($i, $j) with options = $p")
    p match{
        case Nil => 
            //println ("Empty list")
            return (false, s)

        case (c1 :: rest) => 
            //println(s"Trying (i,j) = ($i, $j) with char = $c1")
            val swapped = subst(s, i, j, c1)
            
            // fixpoint can be reduced
            //lazy val satisfy1 = possible(swapped)
            lazy val nextS = fixpoint(swapped)
            lazy val satisfy2 = possible(nextS)

            //if !satisfy1 || !satisfy2
            if !satisfy2
            then 
                //println(s"Pruning because of backtracking")
                return bfsMult(s, i, j, rest)
            else 
                val (thisBranch, finalS) = bfs(nextS)
                if thisBranch
                then 
                    //println("Correct branch, returning solution")
                    return (true, finalS)
                else 
                    //println("Incorrect branch")
                    return bfsMult(s, i, j, rest)
    }
