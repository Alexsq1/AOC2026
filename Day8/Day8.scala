import scala.io.Source

def main() : Unit = 
    val input = readInput()
    val realinput = parse(input)
    println(problem1(realinput))
    println(problem2(realinput))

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
    val ini2: Long = 100000000000000L + ini - 1

    val sb = new StringBuilder()

    for i <- ini2 until (ini2 + l) do
        sb.append(accessOpt(str, i))

    return sb.toString

def accessOpt(str: String, i: Long) : Char = 

    if i < str.length
    then str(i.toInt)
    else
        val (lo, gen) = generation(i, str.length)
        val desp = i - lo
        return accessOpt(str, 2 * gen - desp)

// Given a number, returns (lo, N), where N is the generation step and lo its lower bound
def generation(limit: Long, seedLength: Int) : (Long, Long) =

    def run(limit: Long, acc: Long, seedLength: Int) : (Long, Long) =

        val lowerLimit = seedLength + (acc * (acc + 1)) / 2
        val upperLimit = seedLength + acc + (acc * (acc + 1)) / 2

        if lowerLimit <= limit && limit <= upperLimit
        then return (lowerLimit, acc)
        else return run(limit, acc + 1, seedLength)

    return run(limit, 0, seedLength)
