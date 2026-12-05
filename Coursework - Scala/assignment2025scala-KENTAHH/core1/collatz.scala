// Core Part 1 about the 3n+1 conjecture
//============================================
import scala.annotation.tailrec

object C1 {


// ADD YOUR CODE BELOW
//======================

def collatz(n: Long) : (Long) = 
{
    def collatzRec(n: Long, steps: Long): (Long) = 
    {
        if (n == 1) 
            steps
        else if (n % 2 == 0) 
            collatzRec(n / 2, steps+1)
        else 
            collatzRec((3*n) + 1, steps+1)
    }
    collatzRec(n, 0)
    
}

//(2) 

def collatz_max(bnd: Long) : (Long, Long) = 
{
    val maximum = for (n <- (1L to bnd).toList) yield collatz(n)
    (maximum.max, maximum.indexOf(maximum.max)+1)
}

//(3)
def is_pow_of_two(n: Long) : Boolean = {
    (n > 0 && (n & (n-1)) == 0) 
}

def is_hard(n: Long) : Boolean = 
{
    is_pow_of_two(n)
}


def last_odd(n: Long) : Long = 
{
    def even(n: Long): Boolean = n % 2 == 0
    def odd(n: Long): Boolean = n % 2 == 1
    
    def collatz2(n: Long) : List[Long] = {
        def collatzList(n: Long, list:List[Long]) : List[Long] = 
        {
            if (n == 1)
            1L::list
            else if (n % 2 == 0)
            collatzList(n/2, n::list)
            else
            collatzList((3*n)+1, n::list)
        
        }
        collatzList(n, Nil)
    
    }

    val myList = collatz2(n)
    myList.filter(odd)(1)
    
}


}


