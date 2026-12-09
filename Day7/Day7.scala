//> using dep tools.aqua:z3-turnkey:4.14.1
import com.microsoft.z3.*

import scala.io.Source

def main() : Unit = 
    val input = readInput()
    val realinput = parse(input).sortBy(numdependencies)
    //val realinput = parse(input)
    val xs = realinput
    //println(input)
    //println(realinput)
    println(problem1(realinput))
    problem2(realinput)
    // the final answer is 12465, 15292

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
                    //val newXs = expand(xs)
                    val newXs = xs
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

//def source(h: Hint) : String =
//
//    h match{
//        case Hint.At(s, _, _) => s
//        case Hint.From(s, _, _, _) => s
//        case Hint.Between(s, _, _) => s
//    }

def appearances(h: Hint) : List[String] =

    h match{
        case Hint.At(s, _, _) => List(s)
        case Hint.From(s, t, _, _) => List(s, t)
        case Hint.Between(s, t, u) => List(s, t, u)
    }



//def problem2(xs: List[Hint]) : (Int, Int) = 
def problem2(xs: List[Hint]) : Unit = 


    // context creation
    val ctx = new Context()
    val solver = ctx.mkSolver()

    // variable creation:

    val ids = xs.flatMap(appearances).distinct
    val variables = scala.collection.mutable.Map[String, (RealExpr, RealExpr)]()
    for i <- ids do
        variables(s"$i") = (ctx.mkRealConst(s"x$i"), ctx.mkRealConst(s"y$i"))

    // equation generation

    for i <- xs do
        i match{

            case Hint.At(s, x, y) => 

                // s_x = x, s_y = y
                solver.add(
                    ctx.mkEq( variables(s)(0), ctx.mkReal(x))
                )
                solver.add(
                    ctx.mkEq( variables(s)(1), ctx.mkReal(y))
                )

            case Hint.From(s, ref, x, y) => 

                // s_x = ref_x + x, s_y = ref_y + y
                solver.add(
                    ctx.mkEq( 
                        variables(s)(0), 
                        ctx.mkAdd(
                            variables(ref)(0), ctx.mkReal(x))
                        )
                )

                solver.add(
                    ctx.mkEq( 
                        variables(s)(1), 
                        ctx.mkAdd(
                            variables(ref)(1), ctx.mkReal(y))
                        )
                )
            case Hint.Between(s, ref1, ref2) => 
                
                // s_x = (ref1_x + ref2_x)/2, s_y = (ref1_y + ref2_y)/2

                // with division:
                solver.add(
                    ctx.mkEq( variables(s)(0)
                        , ctx.mkDiv(
                                    ctx.mkAdd( variables(ref1)(0) , variables(ref2)(0))
                                    , ctx.mkReal(2)
                                )
                        ))

                solver.add(
                    ctx.mkEq( variables(s)(1)
                        , ctx.mkDiv(
                                    ctx.mkAdd( variables(ref1)(1) , variables(ref2)(1))
                                            , ctx.mkReal(2)
                                )
                        ))

                
                // with mult
                //solver.add(
                //    ctx.mkEq( 
                //                ctx.mkMul( variables(s)(0) , ctx.mkInt(2))
                //                , ctx.mkAdd( variables(ref1)(0) , variables(ref2)(0))
                //                ))

                //solver.add(
                //    ctx.mkEq( 
                //                ctx.mkMul( variables(s)(1) , ctx.mkInt(2))
                //                , ctx.mkAdd( variables(ref1)(1) , variables(ref2)(1))
                //                ))

        }

    // check satisfiability and return solution
    //println(solver.check())

    solver.check() match{
        case Status.UNSATISFIABLE => 
            println("No solution")

        case Status.SATISFIABLE => 
        
            val model = solver.getModel()
            println( (model.eval(variables("X")(0), true), 
                        model.eval(variables("X")(1), true)))
        
        
    }

    ctx.close()
