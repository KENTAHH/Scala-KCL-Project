// Shunting Yard Algorithm
// by Edsger Dijkstra
// ========================

object C3a {

// type of tokens
type Toks = List[String]

// the operations in the basic version of the algorithm
val ops = List("+", "-", "*", "/")

// the precedences of the operators
val precs = Map("+" -> 1,
		"-" -> 1,
		"*" -> 2,
		"/" -> 2)

// helper function for splitting strings into tokens
def split(s: String) : Toks = s.split(" ").toList

// ADD YOUR CODE BELOW
//======================

// (1) 
def is_op(op: String) : Boolean = (ops.contains(op)) 

def prec(op1: String, op2: String) : Boolean = (precs(op1) >= precs(op2))

def syard(toks: Toks, st: Toks = Nil, out: Toks = Nil) : Toks = 
	val OutputString = toks match
		case Nil => out ++ st
		
		case t::rest if t.toDoubleOption.isDefined => 
			val newOutput = out :+ t
			syard(rest, st, newOutput)

		case t::rest if st.nonEmpty && is_op(st.head) && is_op(t) && prec(st.head, t) => 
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
//syard(split("3 + 4 * ( 2 - 1 )"))  // 3 4 2 1 - * +
//syard(split("10 + 12 * 33"))       // 10 12 33 * +
//syard(split("( 5 + 7 ) * 2"))      // 5 7 + 2 *
//syard(split("5 + 7 / 2"))          // 5 7 2 / +
//syard(split("5 * 7 / 2"))          // 5 7 * 2 /
//syard(split("9 + 24 / ( 7 - 3 )")) // 9 24 7 3 - / +

//syard(split("3 + 4 + 5"))           // 3 4 + 5 +
//syard(split("( ( 3 + 4 ) + 5 )"))    // 3 4 + 5 +
//syard(split("( 3 + ( 4 + 5 ) )"))    // 3 4 5 + +
//syard(split("( ( ( 3 ) ) + ( ( 4 + ( 5 ) ) ) )")) // 3 4 5 + +

 
// (2) 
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
		
	CalculatedNumber


			
// test cases
//compute(syard(split("3 + 4 * ( 2 - 1 )")))  // 7
//compute(syard(split("10 + 12 * 33")))       // 406
//compute(syard(split("( 5 + 7 ) * 2")))      // 24
// compute(syard(split("5 + 7 / 2")))          // 8
// compute(syard(split("5 * 7 / 2")))          // 17
// compute(syard(split("9 + 24 / ( 7 - 3 )"))) // 15

}


