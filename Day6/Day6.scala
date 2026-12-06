import scala.io.Source

def main() : Unit = 
    val input = readInput()
    val realinput = input.map(parse).flatten
    //println(realinput)
    println(problem1(realinput))

    //val map1 = Map(1 -> (11,20), 2 -> (10,22), 3 -> (12,20))
    //val (_, resultingMap) = problem2(realinput, map1)
    //println(resultingMap)
    //println(problem2(realinput, map1))

    val map2 = Map(1 -> (47,30), 2 -> (29,59), 3 -> (56,35))
    println(problem2(realinput, map2))

def readInput(): List[String] = 
    val source = Source.fromFile("input.txt")
    try{
        source.getLines().toList
    } finally{
        source.close()
    }

def parse(str: String) : List[(Int, Int)] = 

    str match{
        case s"$n-$xs" => 
                        val edges = xs.split(',').toList
                        edges.map(v => (n.toInt, v.toInt))
    }

def problem1(xs: List[(Int, Int)]) : Int = 

    val els = xs.map( (i, j) => List(i, j)).flatten
    val elsUniq = els.distinct
    val degrees = elsUniq.map(i => (i, els.count(_ == i)))
    val degreesSorted = degrees.sortBy((_, i) => i)

    //faster way: eliminate all nodes that are not of maximal degree in the same call
    val minDegree = degreesSorted(0)(1)

    val toBeDeleted = degreesSorted.filter((_, d) => d == minDegree).map((i,_) => i)
    val newEls = elsUniq.diff(toBeDeleted)

    newEls match{
        case List(x) => x
        case _ => val newList = xs.filter((i, j) => newEls.contains(i) && newEls.contains(j))
                    return problem1(newList)
    }
    

//def els(xs: List[(Int, Int)]) : Set[Int] =
//    xs.map( (i, j) => Set(i, j)).flatten.toSet

def els(xs: List[(Int, Int)]) : List[Int] =
    xs.map( (i, j) => List(i, j)).flatten.distinct
    
    ///////////////////////////////////////////////////////////////

def degree(xs: List[(Int, Int)], n: Int) : Int =

    val edg = xs.filter( (i, j) => i == n || j == n)
    return edg.length

def adjNodes(xs: List[(Int, Int)], n: Int) : Set[Int] = 
    xs match{
        case Nil => Set()
        case (a, b) :: rest => 
                        if a == n then adjNodes(rest, n) + b
                        else if b == n
                            then adjNodes(rest, n) + a
                        else
                            adjNodes(rest, n)
    }

def distance(xs: List[(Int, Int)], i: Int, j: Int) : Int = 
    def bfs(xs: List[(Int, Int)], visited: Set[Int], acc: Set[Int], goal: Int) : Int = 

        val adjs = acc.map(i => adjNodes(xs, i)).toSet.flatten.diff(visited)
        if adjs.contains(goal) then
            return 1
        else
            return 1 + bfs(xs, visited ++ adjs, adjs, goal)

    if i == j then 0 
    else return bfs(xs, Set(), Set(i), j)


def problem2(xs: List[(Int, Int)], m: Map[Int, (Int, Int)]) : (Int, Int) = 

    val n = els(xs).length
    val k = math.sqrt(n).toInt
    val corners = els(xs).filter(n => degree(xs, n) == 2)
    
    val cq = corners.head
    corners.sortBy(q => distance(xs, cq, q)) match
    {
        case List(ca, cb, cc, cd) =>
        //val List(ca, cb, cc, cd) = corners.sortBy(q => distance(xs, cq, q)) 
        val relativeMap = Map(ca -> (0,0), 
                                cb -> (0, k - 1),
                                cc -> (k - 1, 0),
                                cd -> (k - 1, k - 1))

        val refs = List(1,2,3).map(node => (node , relativeDistances(xs, k, ca, cb, node))).toMap

        val goal = 2026

        val possibleTransformations = for r <- 0 until 4
                                            b <- 0 until 2
                                            yield(b, r)

        val options = possibleTransformations.map( (b, r) => 

                (refs.get(1), refs.get(2), refs.get(3)) match{
                    case (Some(i1, j1), Some(i2, j2), Some(i3, j3)) => 

                        (b, r, 
                        Map(1 -> apply(b, r, k, i1, j1),
                            2 -> apply(b, r, k, i2, j2),
                            3 -> apply(b, r, k, i3, j3)))

                    case _ => (b, r, Map())
                    })

        val correctOption = options.filter((_, _, ml) => correctTraslation(m, ml))
        val (rightTr, rightRotation, _) = correctOption(0)

        val (di, dj) = calcTraslation(rightTr, rightRotation, k, m, refs)

        val (relGoalX, relGoalY) = relativeDistances(xs, k, ca, cb, goal)

        val (i2,j2) = apply(rightTr, rightRotation, k, relGoalX, relGoalY)
        return (i2 + di, j2 + dj)


        case _ => return(-1,-1)
    }

    return (0,0)

// ref1 in (0,0), ref2 in (0, k-1)
def relativeDistances(xs: List[(Int, Int)], k: Int, ref1: Int, ref2: Int, node: Int) : (Int, Int) = 

    val da = distance(xs, node, ref1)
    val db = distance(xs, node, ref2)
    val i = (da + db - k + 1) / 2
    val j = da - i
    return (i, j)




def apply(b: Int, n: Int, k: Int, i: Int, j: Int) : (Int, Int) =
    if b == 1 
    then 
        val (i2, j2) = flip(i,j)
        return rotateN(n, k, i2, j2)
    else 
        return rotateN(n, k, i, j)

def rotateN(n: Int, k: Int, i: Int, j: Int) : (Int, Int) =
    n match{
        case 0 => (i,j)
        case m => 
                    val (i2, j2) = rotate(k, i, j)
                    rotateN(m - 1, k, i2, j2)
    }

def rotate(k: Int, i: Int, j: Int) : (Int, Int) =
    (-j + k - 1, i)

def flip(i: Int, j: Int) : (Int, Int) =
    (j, i)

def correctTraslation(m1: Map[Int, (Int, Int)], m2: Map[Int, (Int, Int)]) : Boolean = 

    def check(x: Int, y: Int, m1: Map[Int, (Int, Int)], m2: Map[Int, (Int, Int)]) : Boolean = 
        (m1.get(x), m2.get(x), m1.get(y), m2.get(y)) match
        {
            case (Some(i1, j1), Some(i2, j2), Some(i3, j3), Some(i4, j4)) => 
                i1 - i2 == i3 - i4 && j1 - j2 == j3 - j4 
            case (None, None, None, None) => true
            case _ => false
        }

    val results = for i <- m1.keys
                        j <- m1.keys if i != j
                        yield(i,j)
    
    return results.forall( (i , j) => check(i, j, m1, m2))

def calcTraslation(b: Int, r: Int, k: Int, m1: Map[Int, (Int, Int)], m2: Map[Int, (Int, Int)]) : (Int, Int) = 

        (m1.get(1), m2.get(1)) match
        {
            case (Some(iReal, jReal) , Some(iRelat, jRelat) ) => 

                val (i2, j2) = apply(b, r, k, iRelat, jRelat)
                return (iReal - i2, jReal - j2)
            case _ => (0,0)
        }

//val xs: List[(Int, Int)] = List((7, 8), (6, 9), (6, 8), (1, 4), (1, 6), (5, 7), (5, 6), (5, 2), (9, 2), (9, 4), (3, 1), (8, 3))
//val m = Map(1 -> (11,20), 2 -> (10,22), 3 -> (12,20))