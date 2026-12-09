import scala.io.Source

def main() : Unit = 
    val input = readInput()
    val realinput = parse(input)
    println(problem1(realinput))
    //println(problem2(realinput))

def readInput(): List[String] = 
    val source = Source.fromFile("input.txt")
    try{
        source.getLines().toList
    } finally{
        source.close()
    }

type Seed = (String, Int, Int)

def parse(str: List[String]) : Seed = 
    val List(s, n, m) = str
    return (s, n.toInt, m.toInt)

def problem1(s: Seed) : String = 
    val (str, ini, l) = s
    val expanded = extend(str, ini + l)
    return access(expanded , ini - 1, l)


def extend(str: String, desired: Int): String = 

    def ext(str: String, acc: Int, desired: Int): String = 

        if str.length >= desired 
        then str
        else
            val n = access((str, acc, acc + 1)).reverse
            return ext(str ++ n, acc + 1, desired)

    ext(str, 0, desired)

def access(s: Seed) : String =
    val (str, ini, l) = s
    return str.drop(ini).take(l)

def problem2(s: Seed) : String = 
    val (str, ini, l) = s
    //return problem1(( str, 100000000000000 + ini, l))
    return problem1(( str, 100 + ini, l))

// Opciones:
// 1: ir expandiendo al ritmo al que generas
// 2: buscar equivalencia de varias generaciones, dividir en varias
// 3: buscar modulos, evitar tanta expansión y buscar una regla . No sé si es posible por el reverse
