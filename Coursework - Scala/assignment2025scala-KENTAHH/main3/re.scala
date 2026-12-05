// Main Part 3 about Regular Expression Matching
//==============================================

object M3 {

enum Rexp {
  case ZERO
  case ONE 
  case CHAR(c: Char) 
  case ALT(r1: Rexp, r2: Rexp) // alternatives 
  case SEQ(r1: Rexp, r2: Rexp) // sequences
  case AND(r1: Rexp, r2: Rexp) // intersections
  case STAR(r: Rexp)           // star
  case REP(r: Rexp, n: Int)    // repetitions
}
import Rexp._


// some convenience for typing some regular expressions

def charlist2rexp(s: List[Char]): Rexp = s match {
  case Nil => ONE
  case c::Nil => CHAR(c)
  case c::s => SEQ(CHAR(c), charlist2rexp(s))
}

import scala.language.implicitConversions

given Conversion[String, Rexp] = (s => charlist2rexp(s.toList))

extension (r: Rexp) {
  def | (s: Rexp) = ALT(r, s)
  def % = STAR(r)
  def ~ (s: Rexp) = SEQ(r, s)
}

// some examples for the conversion and extension:

// val areg : Rexp = "a" | "b"
//  => ALT(CHAR('a'), CHAR('b'))
//
// val sreg : Rexp = "a" ~ "b"
//  => SEQ(CHAR('a'), CHAR('b')) 
//
// val star_reg : Rexp = ("a" ~ "b").%
//  => STAR(SEQ(CHAR('a'), CHAR('b'))) 

// ADD YOUR CODE BELOW
//======================

// (1)
def nullable (r: Rexp) : Boolean = 
  r match {
    case Rexp.ZERO => false
    case Rexp.ONE => true
    case Rexp.CHAR(c) => false
    case Rexp.ALT(r1, r2) => nullable(r1) || nullable(r2)
    case Rexp.SEQ(r1, r2) => nullable(r1) && nullable(r2)
    case Rexp.AND(r1, r2) => nullable(r1) && nullable(r2)
    case Rexp.STAR(r) => true
    case Rexp.REP(r, n) => 
      if (n == 0) true
      else nullable(r)
  }

// (2) 
def der (c: Char, r: Rexp) : Rexp = 
  r match {
    case Rexp.ZERO => Rexp.ZERO
    case Rexp.ONE => Rexp.ZERO
    case Rexp.CHAR(d) => 
      if (c == d) Rexp.ONE
      else Rexp.ZERO
    case Rexp.ALT(r1, r2) => Rexp.ALT(der(c, r1), der(c, r2))
    case Rexp.SEQ(r1, r2) => 
      if (nullable(r1)) Rexp.ALT(Rexp.SEQ(der(c, r1), r2), der(c, r2))
      else Rexp.SEQ(der(c, r1), r2)
    case Rexp.AND(r1, r2) =>
      if (nullable(r1)) Rexp.ALT(Rexp.SEQ(der(c, r1), r2), der(c, r2))
      else Rexp.SEQ(der(c, r1), r2)
    case Rexp.STAR(r) => Rexp.SEQ(der(c, r), Rexp.STAR(r))
    case Rexp.REP(r, n) => 
      if (n == 0) Rexp.ZERO
      else Rexp.SEQ(der(c, r), Rexp.REP(r, n-1))
  }

// (3)
def simp(r: Rexp) : Rexp = 
  r match {
    
    case Rexp.SEQ(r1, r2) =>
      val Term1 = simp(r1)
      val Term2 = simp(r2)
      (Term1, Term2) match {
          case (_, Rexp.ZERO) => Rexp.ZERO
          case (Rexp.ZERO, _) => Rexp.ZERO
          case (_, Rexp.ONE) => Term1
          case (Rexp.ONE, _) => Term2
          case _ => Rexp.SEQ(Term1, Term2)

      }

    case Rexp.ALT(r1, r2) =>
      val Term1 = simp(r1)
      val Term2 = simp(r2)
      (Term1, Term2) match {
            case (r, Rexp.ZERO) => r
            case (Rexp.ZERO, r) => r
            case (a, b) if (a == b) => a
            case _ => Rexp.ALT(Term1, Term2)
      }
    

    case Rexp.AND(r1, r2) =>
      val Term1 = simp(r1)
      val Term2 = simp(r2)
      (Term1, Term2) match {
            case (_, Rexp.ZERO) => Rexp.ZERO
            case (Rexp.ZERO, _) => Rexp.ZERO
            case (a, b) if a ==b => a
            case _ => Rexp.AND(Term1, Term2)
      }

    case Rexp.STAR(r) => Rexp.STAR(r)
    case Rexp.REP(r, n) => Rexp.REP(r, n)
    case Rexp.ZERO => Rexp.ZERO
    case Rexp.ONE => Rexp.ONE
    case Rexp.CHAR(c) => Rexp.CHAR(c)
  
  }


// (4)
def ders (s: List[Char], r: Rexp) : Rexp = 
  s match {
    case  Nil => r
    case (c::cs) => ders(cs, simp(der(c, r)))
  }


def matcher(r: Rexp, s: String): Boolean = 
  nullable(ders(s.toList, r))


// (5) 
def size(r: Rexp): Int = 
  r match {
    case Rexp.ONE => 1
    case Rexp.ZERO => 1
    case Rexp.CHAR(c) => 1
    case Rexp.AND(r1, r2) => 1 + size(r1) + size(r2)
    case Rexp.ALT(r1, r2) => 1 + size(r1) + size(r2)
    case Rexp.SEQ(r1, r2) => 1 + size(r1) + size(r2)
    case Rexp.STAR(r) => 1 + size(r)
    case Rexp.REP(r, n) => 1 + size(r)

  }


// Some testing data
//===================

/*

simp(ALT(ONE | CHAR('a'), CHAR('a') | ONE))   
// => ALT(ALT(ONE,CHAR(a)),ALT(CHAR(a),ONE))
simp(((CHAR('a') | ZERO) ~ ONE) | 
     (((ONE | CHAR('b')) | CHAR('c')) ~ (CHAR('d') ~ ZERO)))   
// => CHAR(a)

matcher(("a" ~ "b") ~ "c", "ab")   // => false
matcher(("a" ~ "b") ~ "c", "abc")  // => true


// the supposedly 'evil' regular expression (a*)* b
val EVIL = SEQ(STAR(STAR(CHAR('a'))), CHAR('b'))


matcher(EVIL, "a" * 1000)          // => false
matcher(EVIL, "a" * 1000 ++ "b")   // => true


// size without simplifications
size(der('a', der('a', EVIL)))             // => 28
size(der('a', der('a', der('a', EVIL))))   // => 58

// size with simplification
size(simp(der('a', der('a', EVIL))))           // => 8
size(simp(der('a', der('a', der('a', EVIL))))) // => 8

// Python needs around 30 seconds for matching 28 a's with EVIL. 
// Java 9 and later increase this to an "astonishing" 40000 a's in
// 30 seconds.
//
// Lets see how long it really takes to match strings with 
// 5 Million a's...it should be in the range of a few
// of seconds.

def time_needed[T](i: Int, code: => T) = {
  val start = System.nanoTime()
  for (j <- 1 to i) code
  val end = System.nanoTime()
  "%.5f".format((end - start)/(i * 1.0e9))
}

for (i <- 0 to 5000000 by 500000) {
  println(s"$i ${time_needed(2, matcher(EVIL, "a" * i))} secs.") 
}

another "power" test case 
simp(Iterator.iterate(ONE:Rexp)(r => SEQ(r, ONE | ONE)).drop(50).next()) == ONE

// the Iterator produces the rexp
//
//      SEQ(SEQ(SEQ(..., ONE | ONE) , ONE | ONE), ONE | ONE)
//
//    where SEQ is nested 50 times.

*/

}
