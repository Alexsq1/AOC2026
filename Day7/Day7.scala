import scala.io.Source

def main() : Unit = 
    val input = readInput()
    val realinput = parse(input).sortBy(numdependencies)
    val xs = realinput
    //println(input)
    //println(realinput)
    println(problem1(realinput))
    println(problem2(realinput))
    val goal = "X"
    val lastMap = fixpoint(goal, xs, Map())
    //println(lastMap.keys)

def readInput(): List[String] = 
    val source = Source.fromFile("input.txt")
    try{
        source.getLines().toList
    } finally{
        source.close()
    }

//type Location = (String, Int, Int)
enum Hint:
    case At (i: String, x: Int, y: Int)
    case From (id: String, idAux: String, dx: Int, dy: Int)
    case Between (id: String, idAux: String, idAux2: String)

def parse(str: List[String]) : List[Hint] = 
    def parse1(s: String) : Hint =
        s match{
            case s"$i is at $n,$m" => Hint.At(i, n.toInt, m.toInt)
            case s"$i is $n,$m from $i2" => Hint.From(i, i2, n.toInt, m.toInt)
            case s"$i is between $i2 and $i3" => Hint.Between(i, i2, i3)
        }
    return str.map(parse1)

def numdependencies(h: Hint) : Int =
    h match{
        case Hint.At(_, _, _) => 0
        case Hint.From(_, _, _, _) => 1
        case Hint.Between(_, _, _) => 2
    }

def problem1(xs: List[Hint]) : (Int, Int) = 

    val goal = "SHOVEL"
    val lastMap = fixpoint(goal, xs, Map())

    lastMap.get(goal) match{
        case Some(x,y) => (x,y)
        case None => (-1,-1)
    }


def fixpoint (goal: String, xs: List[Hint], m: Map[String , (Int, Int)]) : Map[String , (Int, Int)] = 

    m.contains(goal) match{

        case true => m
        case _ => 
                    val newXs = expand(xs)
                    val newMap = allocate(goal, newXs, m)
                    if newMap.size == m.size
                        then newMap
                    else fixpoint(goal, newXs, newMap)
    }

def allocate (goal: String, xs: List[Hint], m: Map[String , (Int, Int)]) : Map[String , (Int, Int)] = 

    if m.contains(goal) 
    then m
    else
        xs match{
            case Nil => m
            case (Hint.At(s, x, y)) :: t => 

                allocate(goal, t, m + (s -> (x, y)))

            case (Hint.From(s, ref, x, y)) :: t => 

                (m.get(s), m.get(ref)) match {

                    case (Some(_), Some(_)) => 
                        allocate(goal, t, m)

                    case (None, Some(xRef, yRef)) => 
                        allocate(goal, t, m + (s -> (x + xRef, y + yRef)))

                    case (Some(xRef, yRef), None) => 
                        allocate(goal, t, m + (ref -> (xRef - x, yRef - y)))
                    
                    //case _ => allocate(goal, t ++ List(Hint.From(s, ref, x, y)), m)
                    case _ => allocate(goal, t, m)
                }

            case (Hint.Between(s, ref1, ref2)) :: t => 

                (m.get(s), m.get(ref1), m.get(ref2)) match
                {
                    case (Some(_), Some(_), Some(_)) => 
                        allocate(goal, t, m)

                    case (None, Some(xRef1, yRef1), Some(xRef2, yRef2)) => 
                        allocate(goal, t, m + (s -> ((xRef1 + xRef2) / 2, (yRef1 + yRef2) / 2)))

                    case (Some(xOrig, yOrig), None, Some(xRef, yRef)) => 
                        allocate(goal, t, m + (ref1 -> (2 * xOrig - xRef, 2 * yOrig - yRef)))

                    case (Some(xOrig, yOrig), Some(xRef, yRef), None) => 
                        allocate(goal, t, m + (ref2 -> (2 * xOrig - xRef, 2 * yOrig - yRef)))

                    //case _ => allocate(goal, t ++ List(Hint.Between(s, ref1, ref2)), m)
                    case _ => allocate(goal, t, m)
                }
        }





def expand(xs: List[Hint]) : List[Hint] = 
    
    val newXs = handleTiplets(handleAdj(handleExtremes(xs))).distinct
    if xs.distinct.length == newXs.length
        then newXs
    else
        expand(newXs)

def extremes (h: Hint) : (String, String) =
    h match{
        case (Hint.Between(_, s, t)) => 
                if s <= t
                then (s, t)
                else (t, s)
                //then List(s, t)
                //else List(t, s)
        case _ => ("","")
        //case _ => List("","")
    }

def handleExtremes(xs: List[Hint]) : List[Hint] = 


    val xs2 = xs.filter(c => numdependencies(c) == 2)

    val reps = for i <- xs2.distinct
                    j <- xs2.distinct if source(i) < source(j) && extremes(i) == extremes(j)
                    yield((source(i) , source(j)))
    
    val newHints = reps.distinct.flatMap ((i,j) => List(Hint.From(i,j,0,0)))
    return (xs ++ newHints).sortBy(numdependencies)

def handleAdj(xs: List[Hint]) : List[Hint] = 

    def shareOther(xs: (String, String), ys: (String, String)) : (String, String) =
        //(xs.toList.diff(ys.toList) (0) , ys.toList.diff(xs.toList) (0))

        val (a,b) = xs
        val (c,d) = ys
        (a == c , a == d , b == c , b == d) match{
            case (true, _, _, _) => (b, d)
            case (_, true, _, _) => (b, c)
            case (_, _, true, _) => (a, d)
            case (_, _, _, true) => (a, c)
            case _ => ("","")
        }

    def share(xs: (String, String), ys: (String, String)) : Boolean =
        //xs.toList.intersect(ys.toList).length > 0
        val (a,b) = xs
        val (c,d) = ys
        return a == c || a == d || b == c || b == d 


    val xs2 = xs.filter(c => numdependencies(c) == 2)

    val reps = for i <- xs2.distinct
                    j <- xs2.distinct 

                        if i != j && source(i) == source(j) && share(extremes(i), extremes(j))

                    yield(shareOther(extremes(i), extremes(j)))
    
    val newHints = reps.distinct.flatMap ((i,j) => List(Hint.From(i,j,0,0)))
    return (xs ++ newHints).sortBy(numdependencies)

def handleTiplets(xs: List[Hint]) : List[Hint] = 

    def shareOther(i: String, xs: (String, String), j: String, ys: (String, String)) : (String, String, String) =
        //(xs.toList.diff(ys.toList) (0) , ys.toList.diff(xs.toList) (0))

        val (a,b) = xs
        val (c,d) = ys

        val l = List(i,a,b,j,c,d).distinct
        return (l(0), l(1), l(2))

    def share(xs: (String, String), ys: (String, String)) : Boolean =
        //xs.toList.intersect(ys.toList).length > 0
        val (a,b) = xs
        val (c,d) = ys
        return a == c || a == d || b == c || b == d 


    val xs2 = xs.filter(c => numdependencies(c) == 2)

    val reps = for i <- xs2.distinct
                    j <- xs2.distinct 

                        if i != j 
                        && source(i) < source(j) 
                        && share((source(i), source(i)), extremes(j))
                        && share((source(j), source(j)), extremes(i))
                        && share(extremes(i), extremes(j))

                    yield( shareOther(source(i), extremes(i), source(j), extremes(j)))
    
    val newHints = reps.distinct.flatMap ((i,j,k) => List(Hint.From(i,j,0,0), Hint.From(i,k,0,0)))
    return (xs ++ newHints).sortBy(numdependencies)



def problem2(xs: List[Hint]) : (Int, Int) = 

    val goal = "X"
    //val newXs = expand(xs)
    val lastMap = fixpoint(goal, xs, Map())

    lastMap.get(goal) match{
        case Some(x,y) => (x,y)
        case None => (-1,-1)
    }

def source(h: Hint) : String =

    h match{
        case Hint.At(s, _, _) => s
        case Hint.From(s, _, _, _) => s
        case Hint.Between(s, _, _) => s
    }


//    val gr = graph(xs)
//    val reqs = dependantPredecessors(gr, goal)
//    val ts = topologicalSort(gr).intersect(reqs)
//    val sortedHints = ts.flatMap(n => xs.filter(h => source(h) == n) )
//
    //val lastMap = fixpoint(goal, sortedHints, Map())


//type Edge = (String, String)
//
//def graph(xs: List[Hint]) : List[Edge] = 
//
//    def one(h: Hint) : List[Edge] = 
//        h match{
//            case Hint.At(_, _, _) => Nil
//            case Hint.From(s, ref, _, _) => List((ref, s))
//            case Hint.Between(s, ref1, ref2) => List((ref1, s), (ref2, s))
//        }
//
//    return xs.flatMap(one)
//
//def topologicalSort(xs: List[Edge]) : List[String] =
//    def ts(xs: List[Edge], els: List[String]) : List[String] =
//
//        xs match{
//            case Nil => els
//            case _ => 
//
//                val degOneIn = xs.map( (_,c) => c).distinct
//                val degZeroIn = els.diff(degOneIn)
//                val nextEdges = xs.filter( (s,_) => !degZeroIn.contains(s))
//                degZeroIn ++ ts(nextEdges, degOneIn)
//        }
//
//    ts(xs, xs.flatMap( (a,b) => List(a, b) ).distinct)

//def dependantPredecessors(xs: List[Edge], i: String) : List[String] =
//
//    def dp(xs: List[Edge], acc: List[String]) : List[String] =
//        acc match{
//            case Nil => acc.distinct
//            case h :: t => 
//                        val ed = xs.filter((_,n) => n == h)
//                        val deps = ed.map((c,_) => c)
//                        deps ++ dp(xs.diff(ed), (t ++ deps).distinct )
//        }
//
//
//    return i :: dp(xs, List(i))
//

val input = readInput()
val xs = parse(input).sortBy(numdependencies)
val goal = "X"
val lastMap = fixpoint(goal, xs, Map())