import scala.io.Source

def main() : Unit = 
    val input = readInput()
    val realinput = input.map(parse).flatten
    //println(realinput)
    println(problem1(realinput))

    //val map1 = Map(1 -> (11,20), 2 -> (10,22), 3 -> (12,20))
    //val (_, resultingMap) = problem2(realinput, map1)
    //println(resultingMap)

    val map2 = Map(1 -> (47,30), 2 -> (29,59), 3 -> (56,35))
    val (_, resultingMap) = problem2(realinput, map2)
    println(resultingMap.get(2026))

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
    

def els(xs: List[(Int, Int)]) : Set[Int] =
    xs.map( (i, j) => Set(i, j)).flatten.toSet
    
def degree(xs: List[(Int, Int)], n: Int) : Int =

    val edg = xs.filter( (i, j) => i == n || j == n)
    return edg.length

def problem2(xs: List[(Int, Int)], m: Map[Int, (Int, Int)]) : (Boolean, Map[Int, (Int, Int)]) = 

    val allEls = els(xs)
    val explored = allEls.intersect(m.keys.toSet)
    if allEls.size == explored.size 
        then (true, m)
    else
        val (newNode, adjs) = nextNode(xs, m)

        adjs.isEmpty match{
            case true => (false, m)
            case _ => 
                        val lastLayer = adjs.map (c => m.get(c) ).flatten
                        val possibleSquares = lastLayer.map((i,j) => adjSq(i,j))
                        val exploredSq = m.values.toSet
                        val cleanedSq = intersections(possibleSquares).diff(exploredSq)
                        return explore(xs, m, newNode, cleanedSq)
        }


def explore(xs: List[(Int, Int)],
            m: Map[Int, (Int, Int)],
            newNode: Int,
            iter: Set[(Int, Int)]) 
                        : (Boolean, Map[Int, (Int, Int)]) = 
    
    val it = iter.iterator

    while (it.hasNext){

            val s1 = it.next()
        
            val newMap = m + (newNode -> s1)
            val (rightBranch, finalMap) = problem2(xs, newMap)
            rightBranch match{
                case true => return (true, finalMap)
                case _ => explore(xs, m, newNode, iter - s1)
            }
        }
    return (false, m)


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


def nextNode(xs: List[(Int, Int)], m: Map[Int, (Int, Int)]) : (Int, Set[Int]) = 

    val allEls = els(xs)
    val explored = allEls.intersect(m.keys.toSet)
    val unexplored = allEls.diff(explored)

    val newLayer = explored.map(c => adjNodes(xs, c))
    val newLayerClean = newLayer.map(c => c.intersect(unexplored))
    val options = newLayerClean.flatten

    val promising = options.maxBy(n => newLayerClean.count (c => c.contains(n)))

    val adjExplored = adjNodes(xs, promising).intersect(explored)
    return (promising , adjExplored)


def adjSq (i: Int, j: Int) : Set[(Int, Int)] = 
    Set(
        (i + 1, j),
        (i - 1, j),
        (i, j + 1),
        (i, j - 1)
    )

def intersections(xs: Set[Set[(Int, Int)]]) : Set[(Int, Int)] =
    xs.foldLeft(xs.flatten)((a, b) => a.intersect(b))



//def distance(xs: List[(Int, Int)], i: Int, j: Int) : Int = 
//    def bfs(xs: List[(Int, Int)], visited: Set[Int], acc: Set[Int], goal: Int) : Int = 
//
//        val adjs = acc.map(i => adjNodes(xs, i)).toSet.flatten.diff(visited)
//        if adjs.contains(goal) then
//            return 1
//        else
//            return 1 + bfs(xs, visited ++ adjs, adjs, goal)
//
//    if i == j then 0 
//    else return bfs(xs, Set(), Set(i), j)
//
//def manhattan(m: Map[Int, (Int, Int)], a: Int, b: Int) : Int =
//
//    (m.get(a), m.get(b)) match{
//        case (Some(i1, j1) , Some(i2, j2)) => math.abs(i2 - i1) + math.abs(j2 - j1)
//        case _ => -1
//    }
//
//// optimise: use sets instead of lists, ignore distinct operations