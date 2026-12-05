// Main Part 5 about a "Compiler" for the Brainf*** language
//============================================================


object M5b {

// !!! Copy any function you need from file bf.scala !!!
//
// If you need any auxiliary function, feel free to 
// implement it, but do not make any changes to the
// templates below.


// DEBUGGING INFORMATION FOR COMPILERS!!!
//
// Compiler, even real ones, are fiendishly difficult to get
// to produce correct code. One way to debug them is to run
// example programs ``unoptimised''; and then optimised. Does
// the optimised version still produce the same result?


// for timing purposes
def time_needed[T](n: Int, code: => T) = {
  val start = System.nanoTime()
  for (i <- 0 until n) code
  val end = System.nanoTime()
  (end - start)/(n * 1.0e9)
}


type Mem = Map[Int, Int]

import io.Source
import scala.util._

// ADD YOUR CODE BELOW
//======================
def load_bff(name: String) : String = 
    Source.fromFile(name).mkString


def sread(mem: Mem, mp: Int) : Int = 
    mem.getOrElse(mp, 0)

def write(mem: Mem, mp: Int, v: Int) : Mem = 
    mem ++ Map(mp -> v)

def jumpRight(prog: String, pc: Int, level: Int) : Int = 
    
    if (pc >= prog.length)
        pc
    else
        prog(pc) match {
            case '[' => jumpRight(prog, pc+1 ,level+1)
            case ']' => 
                if (level == 0) pc+1
                else jumpRight(prog, pc+1, level-1)
            case _ => jumpRight(prog, pc+1, level)
        }


def jumpLeft(prog: String, pc: Int, level: Int) : Int = 
    if (pc < 0)
        pc
    else
        prog(pc) match {
            case ']' => jumpLeft(prog, pc-1, level+1)
            case '[' => 
                if (level == 0) pc + 1
                else jumpLeft(prog, pc-1, level-1)
            case _ => jumpLeft(prog, pc-1, level)
        }


// (6) 
def jtable(pg: String) : Map[Int, Int] = 
  def createTable(pc: Int, table: Map[Int, Int]): Map[Int, Int] = {
     if (pc < 0 || pc >= pg.length)
      table
    else
      pg(pc) match {
        case '[' => 
          val ending = jumpRight(pg, pc+1, 0)
          if (ending >=0 && ending < pg.length)
            createTable(pc+1, table + (pc -> ending))
          else
            createTable(pc+1, table)
        
        case ']' => 
          val opening = jumpLeft(pg, pc-1, 0)
          if (opening >= 0 && opening < pg.length)
            createTable(pc+1, table + (pc -> opening))
          else
            createTable(pc+1, table)

        case _ =>
          createTable(pc+1, table)
      }
  }
  
  createTable(0, Map())

// testcase
//
// jtable("""+++++[->++++++++++<]>--<+++[->>++++++++++<<]>>++<<----------[+>.>.<+<]""")
// =>  Map(69 -> 61, 5 -> 20, 60 -> 70, 27 -> 44, 43 -> 28, 19 -> 6)


def compute2(pg: String, tb: Map[Int, Int], pc: Int, mp: Int, mem: Mem) : Mem = 

  if (pc >= pg.length || pc < 0) mem
  else 
      pg(pc) match {
            case '>' => compute2(pg, tb, pc+1, mp+1, mem)
            case '<' => compute2(pg, tb, pc+1, mp-1, mem)
            case '+' =>
                val current_val = sread(mem, mp)
                val writing = write(mem, mp, current_val+1)
                compute2(pg, tb, pc+1, mp, writing)
            case '-' =>
                val current_val = sread(mem, mp)
                val writing = write(mem, mp, current_val-1)
                compute2(pg, tb, pc+1, mp, writing)
            
            case '.' => 
                val current_val = sread(mem, mp)
                println(current_val.toChar)
                compute2(pg, tb, pc+1, mp, mem)
            
            case '[' =>
                if (sread(mem, mp) == 0)
                    compute2(pg, tb, tb(pc), mp, mem)
                else
                    compute2(pg, tb, pc+1, mp, mem)
            case ']' =>
                if (sread(mem, mp) != 0)
                    compute2(pg, tb, tb(pc), mp, mem)
                else
                    compute2(pg, tb, pc+1, mp, mem)
            case _ => compute2(pg, tb, pc+1, mp, mem)
        }

def run2(pg: String, m: Mem = Map()) : Mem = 
  val table = jtable(pg)
  compute2(pg, table, 0, 0, m)

// testcases
// time_needed(1, run2(load_bff("benchmark.bf")))
// time_needed(1, run2(load_bff("sierpinski.bf")))

// (7) 

def optimise(s: String) : String = 
  val commands = "><+-.[]"
  val cleanCommands = s.filter(commands.contains)
  cleanCommands.replaceAll("\\[-\\]", "0")


def compute3(pg: String, tb: Map[Int, Int], pc: Int, mp: Int, mem: Mem) : Mem = 
 if (pc >= pg.length || pc < 0) mem
  else 
      pg(pc) match {
            case '>' => compute3(pg, tb, pc+1, mp+1, mem)
            case '<' => compute3(pg, tb, pc+1, mp-1, mem)
            case '+' =>
                val current_val = sread(mem, mp)
                val writing = write(mem, mp, current_val+1)
                compute3(pg, tb, pc+1, mp, writing)
            case '-' =>
                val current_val = sread(mem, mp)
                val writing = write(mem, mp, current_val-1)
                compute3(pg, tb, pc+1, mp, writing)
            
            case '.' => 
                val current_val = sread(mem, mp)
                println(current_val.toChar)
                compute3(pg, tb, pc+1, mp, mem)
            
            case '0' => compute3(pg, tb, pc+1, mp, write(mem, mp, 0))
    
            case '[' =>
                if (sread(mem, mp) == 0)
                    compute3(pg, tb, tb(pc), mp, mem)
                else
                    compute3(pg, tb, pc+1, mp, mem)
            case ']' =>
                if (sread(mem, mp) != 0)
                    compute3(pg, tb, tb(pc), mp, mem)
                else
                    compute3(pg, tb, pc+1, mp, mem)
            case _ => compute3(pg, tb, pc+1, mp, mem)
        }
  

def run3(pg: String, m: Mem = Map()) : Mem = 
  val optimisedpg = optimise(pg)
  val table = jtable(optimisedpg)
  compute3(optimisedpg, table, 0, 0, m)


// testcases
//
// optimise(load_bff("benchmark.bf"))          // should have inserted 0's
// optimise(load_bff("mandelbrot.bf")).length  // => 11205
// 
// time_needed(1, run3(load_bff("benchmark.bf")))



// (8)  
def combine(s: String) : String = 
  if (s.isEmpty) ""
  else s.toList match {
    case ('+' | '-' | '<' | '>') :: rest =>
      val head = s.head
      val (same, tail) = s.span(_== head)
      val n = same.length

      var combined = ""
      for (i <- 0 to 25) {
          val m = math.min(26, n-i)
      }

      combined + combine(tail)
    case c :: rest => c.toString + combine(rest.mkString)

  }




// testcase
// combine(load_bff("benchmark.bf"))

def compute4(pg: String, tb: Map[Int, Int], pc: Int, mp: Int, mem: Mem) : Mem = ???


// should call first optimise and then combine on the input string
//
def run4(pg: String, m: Mem = Map()) : Mem = 
  val optimisedmorepg = combine(optimise(pg))
  val table = jtable(optimisedmorepg)
  compute4(optimisedmorepg, table, 0, 0, m)


// testcases
// combine(optimise(load_bff("benchmark.bf"))) // => """>A+B[<A+M>A-A]<A[[....."""

// testcases (they should now run much faster)
// time_needed(1, run4(load_bff("benchmark.bf")))
// time_needed(1, run4(load_bff("sierpinski.bf"))) 
// time_needed(1, run4(load_bff("mandelbrot.bf")))


}
