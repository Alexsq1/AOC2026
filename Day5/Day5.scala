import scala.io.Source

def main() : Unit = 
    val input = readInput()
    val realinput = parse(input)
    //println(input)
    println(realinput)
    println(problem1(realinput))
    println(problem2(realinput))

def readInput(): String = 
    val source = Source.fromFile("input.txt")
    try{
        source.getLines().toList(0)
    } finally{
        source.close()
    }

def parse(str: String) : List[Instruction] = 
    val listIns = str.split(' ').toList
    val clean = listIns.map( i => i.filter( c => c != '[' && c != ']' ))

    def parse1(s: String) : Instruction =
        s match{
            case s"*$n" => Instruction.Mult(n.toInt)
            case s"/$n" => Instruction.Div(n.toInt)
            case s"$n->$m" => Instruction.Subst(n.toInt, m.toInt)
            case "oct" => Instruction.Octal()
            case "bksp" => Instruction.Bksp()
            case xs => Instruction.Append(xs.toInt)
        }

    return clean.map(parse1)

enum Instruction:
    case Append (x: Int)
    case Mult (x: Int)
    case Div (x: Int)
    case Subst (x: Int, y: Int)
    case Octal ()
    case Bksp ()

//[A]: Appends A. (When 0, replaced with A.
//[*A]: Multiplies by A. 
//[/A]: Divides by A, rounded down.
//[A->B]: Replaces all instances of A with B.
//[oct]: Replaces with its octal representation.
//[bksp]: Removes the rightmost digit. (One digit, becomes 0.

def eval(xs: List[Instruction]) : Int = 

    def ev (acc: Int, xs: List[Instruction]) : Int =
        xs match{
            case Instruction.Append (x) :: xxs => 
                ev(10 * acc + x, xxs)
            
            case Instruction.Mult (x) :: xxs => 
                ev(x * acc, xxs)
            
            case Instruction.Div (x) :: xxs => 
                ev(acc / x, xxs)
            
            case Instruction.Subst (x, y) :: xxs => 
                val numSt = acc.toString
                val newSt = numSt.replace(x.toString.head, y.toString.head)
                
                ev(newSt.toInt, xxs)
            
            case Instruction.Octal () :: xxs => 
                ev( acc.toOctalString.toInt, xxs)

            case Instruction.Bksp () :: xxs => 
                ev(acc / 10, xxs)

            case Nil => acc
        }

    return ev(0, xs)

def problem1(xs: List[Instruction]) : Int = 

    val list1 = for i <- xs
                    yield (List(i))

    val list2 = for i <- xs
                    j <- xs
                    yield (List(i, j))

    val list3 = for i <- xs
                    j <- xs
                    k <- xs
                    yield (List(i, j, k))

    val r1 = list1.map(eval)
    val r2 = list2.map(eval)
    val r3 = list3.map(eval)

    return (r1 ++ r2 ++ r3).distinct.sum



def eval2 (acc: Int, ins: Instruction) : Int =

    def trunc(x: Int, y: Int) : Int =
        if y > 9999 then x else y

    ins match{
        case Instruction.Append (x) => 
            trunc(acc , 10 * acc + x)
        
        case Instruction.Mult (x) => 
            trunc(acc , x * acc)
        
        case Instruction.Div (x) => 
            trunc(acc , acc / x)
        
        case Instruction.Subst (x, y) => 
            val numSt = acc.toString
            val newSt = numSt.replace(x.toString.head, y.toString.head)
            
            trunc(acc , newSt.toInt)
        
        case Instruction.Octal () => 
            trunc(acc ,  acc.toOctalString.toInt)

        case Instruction.Bksp () => 
            trunc(acc , acc / 10)
    }

def problem2(xs: List[Instruction]) : Int = 
    return bfs(xs, List(), List(0)).sum


def bfs (ins: List[Instruction], visited: List[Int], toExplore: List[Int]): List[Int] = 
    toExplore match{
        case Nil => visited
        case h :: rest =>
                            val newLayer = ins.map(i => eval2(h, i)).distinct
                            val nlClean = newLayer.filter(n => !visited.contains(n))
                            bfs(ins, visited ++ nlClean, rest ++ nlClean)
    }
