import scala.io.Source

def main() : Unit = 
    val input = readInput()
    println(problem1(input, 2026L))

    //val cache = scala.collection.mutable.Map.empty[(Int, Long) , Set[Long]]

    println(problem2(input.reverse, 2026L).size)

def readInput(): List[String] = 
    val source = Source.fromFile("input.txt")
    try{
        source.getLines().toList
    } finally{
        source.close()
    }

def problem1(input: List[String], acc: Long) : Long = 

    input match{

        case (s"acc = acc + $n if acc > $m") :: t => 
            if acc > m.toLong 
            then problem1(t, acc + n.toLong)
            else problem1(t, acc)

        case (s"acc = acc + $n if acc < $m") :: t => 
            if acc < m.toLong 
            then problem1(t, acc + n.toLong)
            else problem1(t, acc)

        case (s"acc = acc + $n") :: t => problem1(t, acc + n.toLong)

        case (s"acc = $n - acc if acc > $m") :: t => 
            if acc > m.toLong 
            then problem1(t, n.toLong - acc)
            else problem1(t, acc)

        case (s"acc = $n - acc if acc < $m") :: t => 
            if acc < m.toLong 
            then problem1(t, n.toLong - acc)
            else problem1(t, acc)

        case (s"acc = $n - acc") :: t => problem1(t, n.toLong - acc)

        case _ => acc
    }


def problem2(input: List[String], fin: Long) : Set[Long] = 

    input match{
        // ADD, >
        case (s"acc = acc + $n if acc > $m") :: t => 

            val nn = n.toLong
            val mm = m.toLong

            ((fin - nn > mm) , fin <= mm) match{
                case (false, false) => Set()
                case (true, false) => (problem2(t, fin - nn))
                case (false, true) => (problem2(t, fin))
                case (true, true) =>  (problem2(t, fin - nn).union(problem2(t, fin)))
            }

        // ADD, <
        case (s"acc = acc + $n if acc < $m") :: t => 

            val nn = n.toLong
            val mm = m.toLong
            
            
            ((fin - nn < mm) , fin >= mm) match{
                case (false, false) => Set()
                case (true, false) => (problem2(t, fin - nn))
                case (false, true) => (problem2(t, fin))
                case (true, true) =>  (problem2(t, fin - nn).union(problem2(t, fin)))
            }

        // ADD
        case (s"acc = acc + $n") :: t => problem2(t, fin - n.toLong)

        // SUB, >
        case (s"acc = $n - acc if acc > $m") :: t => 

            val nn = n.toLong
            val mm = m.toLong
            
            ((nn - fin > mm) , fin <= mm) match{
                case (false, false) => Set()
                case (true, false) => (problem2(t, nn - fin))
                case (false, true) => (problem2(t, fin))
                case (true, true) =>  (problem2(t, nn - fin).union(problem2(t, fin)))
            }
            
        // SUB, <
        case (s"acc = $n - acc if acc < $m") :: t => 
            val nn = n.toLong
            val mm = m.toLong
            
            ((nn - fin < mm) , fin >= mm) match{
                case (false, false) => Set()
                case (true, false) => (problem2(t, nn - fin))
                case (false, true) => (problem2(t, fin))
                case (true, true) =>  (problem2(t, nn - fin).union(problem2(t, fin)))
            }
            
        // SUB
        case (s"acc = $n - acc") :: t => 
            problem2(t, n.toLong - fin)

        case Nil => Set(fin)
        case _ => Set()

    }


// RULES FOR THE STATIC ANALYSER
/*
    { acc0 == fin - n }
        acc := acc0 + n         //acc := acc0 + n = (fin - n) + n = fin
    { acc == fin }

    { acc0 == n - fin }
        acc := n - acc0         // acc := n - acc0 = n - (n - fin) = n - n + fin = fin
    { acc == fin }


    acc := acc + n if acc > m
                                        (similar for <)
    EQUIVALENT TO

    { acc0 == fin - n , when (fin - n > m);
      acc0 == fin     , when (fin <= m);
    }
        acc0 := 
                if acc > m
                    acc := acc0 + n                 // when (fin - n > m) => acc := acc0 + n = fin - n + n = fin
                else
                    acc := acc0                     // when fin <= m => acc := acc0 = fin
    { acc == fin }



    acc := n - acc if acc > m
    EQUIVALENT TO

    { acc0 == n - fin , when (n - fin > m);
      acc0 == fin     , when (fin <= m);
    }
        acc0 := 
                if acc > m
                    acc := n - acc0                  // when (n - fin > m) => acc := n - acc0 = n - n + fin = fin
                else
                    acc := acc0                     // when fin <= m => acc := acc0 = fin
    { acc == fin }

    { acc0 == fin }
        skip
    { acc == fin }

*/
    //input match{

    //    case (s"acc = acc + $n if acc > $m") :: t => ("add, >", t)
    //    case (s"acc = acc + $n if acc < $m") :: t => ("add, <", t)
    //    case (s"acc = acc + $n") :: t => ("add", t)
    //    case (s"acc = $n - acc if acc > $m") :: t => ("sub, >", t)
    //    case (s"acc = $n - acc if acc < $m") :: t => ("sub, <", t)
    //    case (s"acc = $n - acc") :: t => ("sub", t)
    //    case Nil => ("nil", "nil")
    //    case _ => ("ohter", "other")
    //}