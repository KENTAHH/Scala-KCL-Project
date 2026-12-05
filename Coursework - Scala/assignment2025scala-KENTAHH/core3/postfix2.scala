// Shunting Yard Algorithm 
// including Associativity for Operators 
// =====================================

object C3b {


// type of tokens
type Toks = List[String]

// helper function for splitting strings into tokens
def split(s: String) : Toks = s.split(" ").toList

// left- and right-associativity
enum Assoc {
  case LA 
  case RA 
}
import Assoc._


// power is right-associative,
// everything else is left-associative
def assoc(s: String) : Assoc = s match {
  case "^" => RA
  case _ => LA
}


// the precedences of the operators
val precs = Map("+" -> 1,
  		"-" -> 1,
		"*" -> 2,
		"/" -> 2,
                "^" -> 4)

// the operations in the basic version of the algorithm
val ops = List("+", "-", "*", "/", "^")

// ADD YOUR CODE BELOW
//======================

// (1) 
def is_op(op: String) : Boolean = (ops.contains(op)) 

def prec(op1: String, op2: String) : Boolean = (precs(op1) >= precs(op2))


// (3) 
def syard(toks: Toks, st: Toks = Nil, out: Toks = Nil) : Toks = 
	val OutputString = toks match
		case Nil => out ++ st
		
		case t::rest if t.toDoubleOption.isDefined => 
			val newOutput = out :+ t
			syard(rest, st, newOutput)

		case t::rest if st.nonEmpty && is_op(st.head) && is_op(t) && (assoc(t) == LA && precs(st.head) >= precs(t) || assoc(t) == RA && precs(st.head) > precs(t) ) => 
			val updateStack = st.tail
			val updateOutput = out:+st.head
			syard(toks, updateStack, updateOutput)
		
		case t::rest if is_op(t) => 
			val newStack = t::st
			syard(rest, newStack, out)
	
		
		case t::rest if t == "(" => 
			val addBracket = t::st
			syard(rest, addBracket, out)

		
		case t::rest if t == ")" => 
			val (before, after) = st.span(_!= "(")
			val newBracket = out ++ before
			val newSt = after.tail
			syard(rest, newSt, newBracket)

	
	OutputString


// test cases
// syard(split("3 + 4 * 8 / ( 5 - 1 ) ^ 2 ^ 3"))  // 3 4 8 * 5 1 - 2 3 ^ ^ / +

// (4)
def compute(toks: Toks, st: List[Int] = Nil) : Int =
	
	val CalculatedNumber = toks match
		case Nil => st.head
		case t::rest if t.toIntOption.isDefined =>
			val addStack = t.toInt::st
			compute(rest, addStack)
		case "+"::rest => 
			val a :: b :: tail = st
			val sum = (b + a) 
			val updateList = sum :: tail
			compute(rest, updateList)
		case "-"::rest => 
			val a :: b :: tail = st
			val sum = (b - a) 
			val updateList = sum :: tail
			compute(rest, updateList)
		case "*"::rest => 
			val a :: b :: tail = st
			val sum = (b * a) 
			val updateList = sum :: tail
			compute(rest, updateList)
		case "/"::rest => 
			val a :: b :: tail = st
			val sum = (b / a) 
			val updateList = sum :: tail
			compute(rest, updateList)
		case "^"::rest => 
			val a :: b :: tail = st
			val sum = math.pow(b, a).toInt
			val updateList = sum :: tail
			compute(rest, updateList)

	CalculatedNumber



// test cases
//compute(syard(split("3 + 4 * ( 2 - 1 )")))  // 7
//compute(syard(split("10 + 12 * 33")))       // 406
//compute(syard(split("( 5 + 7 ) * 2")))      // 24
//compute(syard(split("5 + 7 / 2")))          // 8
//compute(syard(split("5 * 7 / 2")))          // 17
//compute(syard(split("9 + 24 / ( 7 - 3 )"))) // 15
//compute(syard(split("4 ^ 3 ^ 2")))          // 262144
//compute(syard(split("4 ^ ( 3 ^ 2 )")))      // 262144
//compute(syard(split("( 4 ^ 3 ) ^ 2")))      // 4096
//compute(syard(split("( 3 + 1 ) ^ 2 ^ 3")))  // 65536

}
