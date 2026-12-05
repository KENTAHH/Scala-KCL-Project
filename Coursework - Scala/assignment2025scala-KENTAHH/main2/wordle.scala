// Main Part 2 about Evil Wordle
//===============================


object M2 { 

import io.Source
import scala.util._

// ADD YOUR CODE BELOW
//======================


//(1)
def get_wordle_list(url: String) : List[String] = 
  Try(Source.fromURL(url).getLines().toList).getOrElse(Nil)
  

//val secrets = get_wordle_list("https://urbanchr.github.io/pep/wordle.txt")
//secrets.length // => 12972
//secrets.filter(_.length != 5) // => Nil

//(2)
def removeN[A](xs: List[A], elem: A, n: Int) : List[A] = 

  (xs, n) match {
    case (Nil, _) => Nil
    case (h :: t, n) if h == elem && n > 0 => removeN(t, elem, n-1)
    case (h :: t, _) => h :: removeN(t, elem, n)
  }
  

//removeN(List(1,2,3,2,1), 3, 1)  // => List(1, 2, 2, 1)
//removeN(List(1,2,3,2,1), 2, 1)  // => List(1, 3, 2, 1)
//removeN(List(1,2,3,2,1), 1, 1)  // => List(2, 3, 2, 1)
//removeN(List(1,2,3,2,1), 0, 2)  // => List(1, 2, 3, 2, 1)

// (3)
enum Tip {
  case Absent
  case Present
  case Correct 
}

def pool(secret: String, word: String) : List[Char] = 
  if (secret.length == 0 || word.length() == 0) 
      Nil
  else if (secret.head == word.head) 
      pool(secret.tail, word.tail)
  else 
      secret.head :: pool(secret.tail, word.tail)


  
def aux(secret: List[Char], word: List[Char], pool: List[Char]) : List[Tip] = 
  if (secret.length == 0 || word.length == 0) 
      Nil
  else if (secret.head == word.head)
    Tip.Correct :: aux(secret.tail, word.tail, pool)
  else if (secret.head != word.head && pool.contains(word.head))
    Tip.Present :: aux(secret.tail, word.tail, removeN(pool, word.head, 1))
  else
    Tip.Absent :: aux(secret.tail, word.tail, pool)


def score(secret: String, word: String) : List[Tip] = 
  aux(secret.toList, word.toList, pool(secret, word))


// score("chess", "caves") // => List(Correct, Absent, Absent, Present, Correct)
// score("doses", "slide") // => List(Present, Absent, Absent, Present, Present)
// score("chess", "swiss") // => List(Absent, Absent, Absent, Correct, Correct)
// score("chess", "eexss") // => List(Present, Absent, Absent, Correct, Correct)

// (4)
//Forgot to use pattern matching above lol
def eval(t: Tip) : Int = 
  t match 
  {
    case Tip.Correct => 10
    case Tip.Present => 1
    case Tip.Absent => 0
  }
  


def iscore(secret: String, word: String) : Int = 
  score(secret, word).map(eval).sum


//iscore("chess", "caves") // => 21
//iscore("chess", "swiss") // => 20

// (5)
def lowest(secrets: List[String], word: String, current: Int, acc: List[String]) : List[String] = 

    if (secrets.length == 0)
      acc
    else 
    {
      val head = secrets.head
      val tail = secrets.tail
      val newNumber = iscore(secrets.head, word)

      if (newNumber == current) 
      {
        val newacc = head :: acc
        lowest(tail, word, current, newacc)
      }
      else if (newNumber < current)
        lowest(tail, word, newNumber, List(head))
      else
        lowest(tail, word, current, acc)

    }


def evil(secrets: List[String], word: String) : List[String] = 
  val current = Int.MaxValue
  val acc = Nil
  lowest(secrets, word, current, acc)


val secrets = get_wordle_list("https://urbanchr.github.io/pep/wordle.txt")

//evil(secrets, "stent").length
//evil(secrets, "hexes").length
//evil(secrets, "horse").length
//evil(secrets, "hoise").length
//evil(secrets, "house").length

// (6)
def frequencies(secrets: List[String]) : Map[Char, Double] = 
  val BigList = secrets.flatMap(_.toList)
  val numberOfLetters = BigList.groupBy(identity).map {case (letter, number) => letter -> number.length}

  val total = BigList.length.toDouble

  numberOfLetters.map {case (letter, frequency) => letter -> (1.0 - (frequency / total)) }



// (7)
def rank(frqs: Map[Char, Double], s: String) : Double = 
  if (s.length == 0) 0.0
  else 
  {
    val summation = s.toList.map(c => frqs.getOrElse(c, 0.0)).sum
    summation
  }

def ranked_evil(secrets: List[String], word: String) : List[String] = 
  val worstScore = evil(secrets, word)
  val freq = frequencies(secrets)
  val ranking = worstScore.map(s => rank(freq, s))
  val maximum = ranking.max
  worstScore.filter(s => rank(freq, s) == maximum)


}
