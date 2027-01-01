/********************************
 * Final Exam: Advanced Programming, by Andrzej Wąsowski
 * IT University of Copenhagen, Autumn 2022: 04 January 2023
 *
 * The exam consists of 11 questions to be solved within 4 hours.
 *
 * You can use any function from the course (textbook, exercises) in the
 * solutions, as well as any standard library functions. You can access any
 * static written material, also online, but you are not allowed to communicate
 * with anybody or with anything (bots). Using GitHub copilot during exam is
 * not allowed. By submitting you legally declare to have solved the problems
 * alone, without communicating with anybody.
 *
 * Solve the tasks in the file 'Exam.scala' (this file) found in zip archive
 * made available on LearnIt.
 *
 * Submit this file and only this file to learnIT. Do not convert to any other
 * format than .scala. Do not submit the entire zip archive. Do not reorder the
 * answers, and do not remove question numbers from the file. The only accepted
 * file format is '.scala'.
 *
 * Keep the solutions within 80 columns width to make grading easier.
 *
 * The answers will be graded manually. We focus on the correctness of ideas,
 * the use of concepts, clarity, and style. We are permissive on minor issues
 * such as semicolons, commas, other punctuation, small deviations in function
 * names, switching between curried and not curried arguments, etc. We will not
 * check whether the type inference succeeds. It suffices that a human reader
 * could infer types.
 *
 * We do not recommend solving questions to the point when they compile and
 * pass tests. Dependency problems and other technical issues can take a lot of
 * time, so only do this, once you are done with drafting all answers. If you
 * do compile, the files are set up for scala-cli 0.1.18 with the necessary
 * library dependencies configured, and the source files from the semester are
 * included.
 *
 * The percentage included at the beginning of each question will be used as a
 * soft indicative weight in grading.
 *
 * Good luck!
 */
package adpro

import org.scalacheck.{Arbitrary, Gen, Prop}
import Arbitrary.*, Prop.*
import org.scalactic.Equality

import fpinscala.answers.laziness.LazyList
import fpinscala.answers.state.*
import fpinscala.answers.monoids.Foldable
import fpinscala.answers.parallelism.Par
import fpinscala.answers.monads.Monad

object ExceptionalOptions:

  import scala.collection.immutable.List

  /* Q1. (10%) Let `f` be an impure function that may throw an exception (an
   * object of a class that refines java.lang.Throwable). We want to use `f` in
   * a purely functional program without exceptions.  It would be nice to be
   * able to have a way to convert any such function to a safe function that
   * returns an `Option` value instead of throwing an exception.
   *
   * Implement function `SafeTotal` that converts a function of type `A => B`
   * into a function of type `A => Option[B]` that returns `None` whenever an
   * exception has been thrown. Otherwise it should return `Some` with a value
   * of type `B` produced by `f`.
   *
   * You will need to use impure exception handling to solve this. This is
   * allowed in question Q1. Exception handling in Scala works like in Java,
   * Here is a brief overview of the syntax:
   *
   * try
   *   // some code that may throw an exception of type T
   * catch
   *   case e: T => // some code that handles the exception e of type T and 
   *                // produces a value of the same type as the main block above
   *
   * More info (but not necessary to read): 
   *
   * https://docs.scala-lang.org/scala3/book/fp-functional-error-handling.html */


  /*
    How to think:
      Clue words: "converts a function of type A => B into a function of type A => Option[B]". You must RETURN A FUNCTION.
      So look only at the result type first, and write the outer shape before anything else:
        want: A => Option[B]            so start with       a => ???
      Now you ave an 'a: A' and 'f: A => B', and you need an Option[B]. There is only one thing you can do with them; f(a),
      which is a B. The text then gives you two cases:
        "returns None whenever an exception has been thrown"    -> None
        "Otherwise it should return Some with a value"          -> Some(f(a))
      
      In Scala, try/catch is an EXPRESSION. It has a value, just like if/else, so you do not need a variable or a 'return'.

      TRAP 1:
        the 'try' must be INSIDE the function, after a =>. This ones is wrong:
          try { a => Some(f(a))} catch ...
        Here the try only protects the CREATION of the function, and that never fails. The exception comes later, when 
        somebody calls it, and then the try is long gone.

      TRAP 2:
        catch Throwable and not Exception. The text says "an object of a class that refines java.lang.Throwable". Some of
        them, for example NotImplementedError (that is what ??? throws), are not Exceptions. In this file case _: Exception
        does not even compile: the import of Prop.* at the top also brings in ScalaCheck's own Exception, which is 
        something else. The normal one is then written java.lang.Exception.

        We write _ and not  e  because we do not use the exception itself. 
  */
  def SafeTotal[A,B](f: A => B): A => Option[B] = 
    a =>
      try Some(f(a))
      catch case _: Throwable => None



  /* Q2. (5%) Use `SafeTotal` to implement the `headOption` function for
   * standard library lists by turning `head` to be safe.
   *
   * Notice that this question can be solved without answering Q1. */

  /*
    How to think:
      Clue words: "Use SafeTotal ... by turning 'head' to be safe". You are told what to use, so do not write a match on
      the list. Find out what the A and B of SafeTotal are here:
        SafeTotal:    (A => B)          gives A => Option[B]
        head:         List[A] => A      gives List[A] => Option[A]
      
      'head' is a method on List. As a function it is written _.head, which is short for l => l.head .

      SafeTotal gives a FUNCTION back, and we need an Option[A]. So we must also call it with l. That is why there are
      two argument lists:
        SafeTotal(_.head)         a function      List[A] => Option[A]
                          (l)     now the result  Option[A]
      Why do we write [List[A], A]? If you write only _.head , then Scala does not know the type of _, and you get the 
      error "value head is not a member of Any". This does the same thing:
        SafeTotal((l: List[A]) => l.head)(l)
      
      "Can be solved without answering Q1": you only need the TYPE of SafeTotal. So answer this one even if Q1 is still 
      ???.

  */

  def headOption[A](l: List[A]): Option[A] = 
    SafeTotal[List[A], A](_.head)(l)

end ExceptionalOptions




object PrimesAndLaziness:

  import fpinscala.answers.laziness.*
  import fpinscala.answers.laziness.LazyList.*

  /* The value `primes` below refers to a lazy list of sorted prime numbers
   * computed using the Sieve of Erastothenes implemented in the function
   * `primeFrom`. Read the code briefly and proceed to the question below.  Do
   * not worry, if you do not remember why this algorithm works. You only need
   * to roughly understand that it produces a lazy list of prime numbers. */

  def primeFrom(naturals: LazyList[Int]): LazyList[Int] =
    val p = naturals.headOption.get
    cons(p, primeFrom(naturals.filter { _ % p != 0 }))

  /** A list of the following form: `LazyList(2, 3, 5, 7, 11, ...)` */
  lazy val primes = primeFrom(from(2))



  /* Q3 (10%). Implement a function `primesApart` which uses `primes` and
   * returns a lazy list of pairs of consecutive prime numbers such that the
   * difference between the second and the first number in each pair is exactly
   * `n`, where `n` is an even number.
   *
   * For example: `primesApart(2)` should be a list of the form: 
   * `LazyList((3, 5), (5, 7), (11, 13), (17, 19), ...  )`.
   *
   * Use `primesApart` to find 
   * - The first two prime numbers `p1`, `p2` that are 10 apart (p2 - p1 == 10)
   * - The second next pair `p3, p4` with the same property. */

  /*
    How to think:
      Clue words: "pairs of CONSECUTIVE". This is the same trick as in Q1 of the 2024 set: zip the list with its own tail.
        primes            2     3     5     7     11 ...
        primes.drop(1)    3     5     7     11    13 ...
        zip             (2,3) (3,5) (5,7) (7,11)  (11,13)
      
      Next clue: "such that the difference ... is exactly n". "Such that" means that you keep some elements and throw 
      the others away: filter.
        filter, n = 2         (3,5) (5,7)           (11,13) ...
      Soo the whole answer is one line: zip, then filter. Always check it with the example in the text, as we just did.

      This is the LazyList from the book, not the one from Scala. It has no 'tail', so use drop(1). Look in 
      LazyList.scala when you are not sure what there is.

      TRAP:
        the order in the pair. The second number is the biggest, so it is b - a and not a - b.
      
      TRAP:
        never call this with a number where no pair exists, such as 0 or -2. There are infinitely many primes, so filter 
        would search for ever. This becomes important in Q5.
  */

  def primesApart(n: Int): LazyList[(Int,Int)] = 
    primes.zip(primes.drop(1)).filter {(a, b) => b - a == n}
  
  /*
    How to think, part 2:
      "Use primesApart to find" the first and the second pair. So these are the first and the second element of
      primesApart(10).
        have:     LazyList[(Int, Int)]
        want:     (Int, Int)
      
      headOption gives the first element as an Option, and .get takes it out. Normally you should avoid .get, but here
      we know that the pair exists, and the given code in primeFrom does the same thing.

      For the second pair, drop one first.
      The left side (p1, p2) is a pattern. It splits the pair in two values.

      The results are (138, 149) and (181, 191). Notice that 3 and 13 are also 10 apart, but they are not consecutive:
      5, 7 and 1 are between them
  */

  lazy val (p1, p2): (Int, Int) = primesApart(10).headOption.get
  lazy val (p3, p4): (Int, Int) = primesApart(10).drop(1).headOption.get


  
  /* Q4 (5%).  Explain in English how your solution uses laziness: 
   * - Name all the non-strict operators used in `primesApart` and in `primeFrom`
   * - Explain what would happen if these operators were strict instead. */

  /*
    How to think:
      This is a "write in English" question, but it is really two small tasks. Answer them one by one, in the same order
      as in the texr.

      Task 1, "name all the non-strict operators". Go through the code of the two functions and write down every operator.
      Then ask about each one: "Can it give me an answer without going through the whole list?"
        primeFrom:      headOption, cons, filter
        primesApart:    zip, drop, filter
      
      You can see it in LazyList.scala. Look for => in front of a type, as in cons(hd: => A, tl: => LazyList[A]).
      Such an argument is "by name": it is not computed before somebody needs it. An operator that is built with cons, or 
      with foldRight (z: => B), gets its laziness from there.

      Task 2, "what would happen if they were strict". Take the most important one, cons, and follow the program by hand:
        primeFrom(from(2))
          needs cons(2, primeFrom(...))         strict: compute the argument
            needs cons(3, primeFrom(...))       first, before cons is called
              needs cons(5, primeFrom(...))
                ...                             it never ends
      
      So the word you must have in your answer is that it does not TERMINATE, and the reason is that the list is INFINITE

      TRAP:
        do not only write "it would be slower". For an infinite list the difference is between an answer and no answer 
        at all.

      Below is an example of what could be written:
  */
  // Answer:
    /*
      The non-strict operators in primeFrom are 'cons', 'filter' and 'headOption'. 'cons' takes both the head and the
      tail by name, so the recursive call primeFrom(...) in the tail is not computed until somebody asks for the next
      prime. 'filter' only searches until it finds the next number that is kept, and leaves the rest of the list 
      unevaluated. 'headOption' only looks at the first element.

      The non-strict operators in primesApart are 'zip', 'filter' and 'drop'. 'zip' builds the pairs one at a time, when
      they are needed. 'filter' stops at the first pair with the difference n and suspends the rest. 'drop(1)' only goes
      past one element and does not touch the remaining list. So we only compute as many primes as we need to find the
      pairs we ask for.

      If these operators were strict, the program would not terminate, because the list of primes is infinite. A strict
      'cons' would evalute the recursive call primeFrom(...) before returning, and that call would do the same, so we
      would get infinite recursion (in practice a stack overflow) before we had even one prime. A strict 'filter', 'zip' or
      'drop' would try to go through the whole infinite list before returning, so it would run for ever or use up the
      memory. 
    */


  
  /* Q5 (10%) Write a property-based test checking that for all even numbers
   * `n` such that `n <= 20` the call `primesApart(n)` generates a lazy list
   * of pairs in which the elements in the first 5 pairs are apart by `n`.
   *
   * Notice that you can still answer this question, even if you have not
   * answered questions Q3 and Q4. */

  /*
    How to think:
      Clue words:
        "property-based test" and "for all even numbers n". So it is a forAll, and n is the random thing. Start with the
        skeleton:
          forAll(generator for n) { n => something true}
      
      Step 1, the generator. "Even numbers n such that n <= 20". Do not make any Int and hope that it fits. Build it so
      that it is ALWAYS right:
        Gen.choose(1, 10)                   1, 2, 3, ....., 10
        Gen.choose(1, 10).map(_ * 2)        2, 4, 6, ....., 20    all are even.
      This works for many questions: choose something simple and map it to what you need. (Here choose is from
      ScalaCheck, and it includes both ends.)

      Step 2, the body. Translate the sentence piece by piece:
        "the call primesApart(n)"                 primesApart(n)
        "the first 5 pairs"                       .take(5)
        "in which the elements ... are apart"     .forAll { ... }
        "by n"                                    (a, b) => b - a == n

      TRAP 1:
        The text only says n <= 20, so 0 and -2 also fit. But there are no such pairs of primes, and then primesApart
        searches for ever (see Q3). That is why we start at 2. Write one line about it in the exam.

      TRAP 2:
        do not use forAll {(n: Int) => (n % 2 == 0 && n <= 20) ==> ...}. It has the same problem with negative numbers,
        and it throws away most of the random values.

      TRAP 3:
        Remember take(5). Without it, forAll goes through an infinite list and never finishes.
      
      There are two different forAll here. The outer one is from ScalaCheck and makes random values. The inner one is a 
      method on the LazyList and checks all elements. (On a normal List it is spelled forall.)

      Why forAllNoShrink? When a test fails, forAll tries smaller values of n to find a simpler example. It does not know
      our generator then, so it also tries 0 and odd numbers, and the test can hang instead of telling you what is wrong.
      If you only remember forAll in the exam, use it. When the code is right, there is no difference. 
  */

  class primesApartTest 
    extends org.scalacheck.Properties("primesApartTest"): 

    property("Elements in pairs returned by primesApart differ by n") = 
      forAllNoShrink(Gen.choose(1, 10).map(_ * 2)) { n => 
        primesApart(n).take(5).forAll {(a, b) => b - a == n}
      }

  end primesApartTest

end PrimesAndLaziness



object ApplesToApples:

  /* Consider the type class Better[T] defined below, which allows  to choose a
   * better one between two of values of type T, for T implementing Better[T]. */

  trait Better[T]: 
    /** True if and only if `left` is "better" than `right` */
    def leftBetter(left: T, right: T): Boolean 

  case class Apple(weight: Int)

  /** Returns a better of the two values provided. */
  def pickBetter[T: Better](left: T, right: T): T = 
    if summon[Better[T]].leftBetter(left, right) 
    then left 
    else right

  val bigApple = Apple(1000)
  val smallApple = Apple(10)



  /* Q6 (10%). The assertion below does not compile. Explain in English why it
   * does not compile and then add necessary code before the assertion so that
   * pickBetter can be used to pick a larger apple. */

  /*
    How to think:
      Clue words:
        "does not compile", "explain why" and "add necessary code". When you see a type class (a trait with a type
        parameter, here Better[T]), the missing thing is nearly alwayd a GIVEN, also called an instance.
      To see it, read the signature of pickBetter:
        def pickBetter[T: Better](left: T, right: T): T
      
      [T: Better] is a context bound. It is a short way to write this:
        def pickBetter[T](left: T, right: T)(using Better[T]): T
      
      So there is a hidden argument! For apples T is Apple, and the compiler must find a given Better[Apple] by itself.
      There is none in the file.

      The recipe for an instance is always the same:
        given TypeClass[MyType] with
          def ... = ...               <- all the methods without a body in the trait

      Better has one such method, leftBetter. "Pick a LARGER apple" tells you what better means: a bigger weight.

      TRAP: 
        "before the assertion". The given must be there when the assertion runs, so write it above.

      TRAP:
        use > and not >=. The comment in the trait says "true if and onlu if left is better", and two equal apples are 
        not better than each other
  */

  // Answer:
    /*
      pickBetter has the context bound [T: Better], which means that it takes an implicit (using) parameter of type
      Better[T]. In the assertion T is Apple, so the compiler has to find a given instance of Better[Apple]. No such
      instance is defined, so the compiler does not know how to compare two apples, and it reports an error. The code
      compiles when we provide the instance:
    */ 

  given Better[Apple] with
    def leftBetter(left: Apple, right: Apple): Boolean =
      left.weight > right.weight

  assert(pickBetter(bigApple, smallApple) == bigApple)



  /* Q7. (10%) Make it possible to check whether one value of T is better than
   * another value of T using an infix method `betterThan` so that the
   * following assertion compiles and is satisfied. Use the `leftBetter`
   * method.
   *
   * If you do not know how to do this for any type T, it still makes sense to
   * make it possible just for the Apple type (it will give some points).
   */

  /*
    How to think:
      Clue words:
        "using an infix method". We want to write
          bigApple betterThan smallApple
      And that is the same as bigApple.betterThan(smallApple) . But Apple has no method betterThan, and T can be any type,
      so we cannot go and add it to a class. Adding a method to a type from the outside is an EXTENSION.

      Build it in small steps:
        1. what stands left of the name?          extension (left: T)
        2. what stands right of it?               def betterThan (right: T)
        3. what does it return?                   Boolean ( it is inside an assert)
        4. T is any type                          extension [T](left: T)
        5. T must have a Better instance          extension [T: Better](left: T)
        6. used without dot and ( )               infix def
      
      Step 5 comes from the text: "Use the 'leftBetter' method". That method is inside Better[T], so we must ask for a 
      Better[T]. We get hold of it with summon, in the same way as the given code in pickBetter. If you forget how to 
      do it, look there.

      The easier version from the hint, which only gives some of the points, works for apples only:
        extension (left: Apple)
          infix def betterThan(right: Apple): Booelan =
            summon[Better[Apple]].leftBetter(left, right)
      
      If you get stuck on the general one, write this one first. Then replace Apple with T and add [T: Better]

  */

  extension [T: Better](left: T) 
    infix def betterThan(right: T): Boolean =
      summon[Better[T]].leftBetter(left, right)

  assert(bigApple betterThan smallApple)

end ApplesToApples



object SizedLists: 

  /* The type `SizedList` below models a linked list (like Scala's `List`) so
   * that the type system knows how long the list is. An empty list of `A`s has
   * type `SizedList[A, Null]`. A list containing a single `A` value has type
   * `SizedList[A, Inc[Null]]`. A list containing `n` values of `A` has a type
   * `SizedList[A, Inc[...[Inc[Null]]]`, where there are `n` occurrences of the
   * `Inc` nestings in the second type parameter. The lists `l0` and `l1` below
   * are examples of values of this type. */
  
  case class Inc[A]()
   
  enum SizedList[+A, S]:
    case Empty extends SizedList[Nothing, Null]
    case Cons[A, S](hd: A, tl: SizedList[A, S]) 
      extends SizedList[A, Inc[S]]

  import SizedList.*

  val l0: SizedList[Int, Null] = Empty



  /* Q8. (5%) Write the type annotation in the declaration below that
   * explicitly states the type of `l1`. Then write an expression with an 
   * explicit type annotation for a list `l2` that contains three elements 
   * 3, 1, 4. */

  /*
    How to think:
      Do not be scared by the types. Inc is only a way to COUNT, and there is one Inc for every element in the list:
        0 elements            SizedList[Int, Null]
        1 element             SizedList[Int, Inc[Null]]
        2 elements            SizedList[Int, Inc[Inc[Null]]]
        3 elements            SizedList[Int, Inc[Inc[Inc[Null]]]]

      l1 has one element (41), and l2 must have three.

      You can also get it from the definition. Cons takes a tail of size S and gives a list of size Inc[S]. l0 has size
      Null, so Cons(41, l0) has size Inc[Null]

      To write l2, start from the outside with the first element, and finish with Empty: 3, then 1, then 4, then 
      nothing.

      TRAP:
        this question wants the type written explicitly, so also l1 must be changed. Only the part after colon is new.
      
      Check yourself: count the Cons and count the Inc. It must be the same number. If you get it wrong, the compiler
      tells you. 
  */

  //val l1 = Cons(41, l0)       -> given in the exam
  val l1: SizedList[Int, Inc[Null]] = Cons(41, l0)

 
  val l2: SizedList[Int, Inc[Inc[Inc[Null]]]] = 
    Cons(3, Cons(1, Cons(4, Empty)))


  
  /* For `SizedList`s we can write a safe version of `head` and `tail` that
   * can only be applied to a non-empty list. The implementations are included
   * below. Read and understand them. */

  def head[A, S](l: SizedList[A, Inc[S]]): A = l match 
    case Cons(hd, tl) => hd
  
  def tail[A, S](l: SizedList[A, Inc[S]]): SizedList[A, S] = l match 
    case Cons(h, tl) => tl



  /* Q9. (10%) Write a function 'third' that given a sized list of `A`s returns
   * the third element in the list. The function should only be allowed to be 
   * called on a list containing at least three elements. */


  /*
    How to think:
      Clue words:
        "should only be allowed to be called on a list containing at least three elements". "Only be allowed" means that
        the TYPE must stop wrong calls. So the hard part here is the signature, not the code

      Learn from the example just above:
        head needs at least 1 element               l: SizedList[A, Inc[S]]
        third needs at least 3 elements             l: SizedList[A, Inc[Inc[Inc[S]]]]

      Why S at the end and not Null? S can be anything, so it means "and maybe more elements":
        Inc[Inc[Inc[Null]]]             exactly three
        Inc[Inc[Inc[S]]]                three or more
      It returns one element, so the result type is A. It is not an Option[A], because it can never fail, That is the
      point of having sized lists.

      For the body, use what you have: the third element is the head, after you have removed the two elements.
        l                 3, 1, 4         size Inc[Inc[Inc[S]]]
        tail(l)           1, 4            size Inc[Inc[S]]
        tail(tail(l))     4               size Inc[S]
        head(...)         the answer: 4

      Pattern matching is just as good:
        l match
          case Cons(_, Cons(_, Cons(x, _))) => x
  */
  def third[A, S](l: SizedList[A, Inc[Inc[Inc[S]]]]): A =
    head(tail(tail(l)))



  /* Q10. (15%) Write a function `append` that adds an element to the end of the
   * List of type `Sized[A, S]` for any `A` and any `S`. Use recursion and respond to
   * the question in English below. */

  /*
    How to think:
      Step 1, the signature. The dots follow the text from left to right:
        "for any A and any S"                 [A, S]
        "adds an element"                     a: A
        "to the List of type Sized[A, S]"     l: SizedList[A, S]
        what is the size afterwards?          one more, so Inc[S]

      Here it is S and not Inc[S] in the argument, because you mau also append to an empty list.

      Step 2, the recursion. Forget the sizes for a moment, and write it as for a normal list. There is one case for each
      case in the enum:
        Empty               the new element becomes the only one
        Cons(hd, tl)        keep hd in front, and append to the tail
      
      Example: append(4, [3, 1])
                  = Cons(3, append(4, [1]))
                  = Cons(3, Cons(1, append(4, [])))
                  = Cons(3, COns(1, Cons(4, Empty)))
      
      Step 3, check the sizes in both cases. The result must be Inc[S]:
        Empty           S is Null, Cons(a, Empty) has size Inc[Null]. Good.
        Cons(hd, tl)    S is Inc[S1], where S1 is the size of tl.
                        append(a, tl) has size Inc[S1], and that is S.
                        Cons(hd, ...) has one more: Inc[S]. Good
      
      TRAP:
        do not put the element first, Cons(a, l). It has the right type, so the compiler accepts it, but the question
        says "to the END".

      TRAP: 
        always write the result type when the recursion is polymorphic. Scala cannot find the type of a recursive 
        function by itself.
  */

  def append[A, S](a: A, l: SizedList[A, S]): SizedList[A, Inc[S]] = 
    l match
      case Empty => Cons(a, Empty)
      case Cons(hd, tl) =>
        Cons(hd, append(a, tl))       //<- the polymorphically recursive call 
    

  /* Mark the polymorphically recursive call in your solution. Describe in
   * English what the type parameters are instantiated to in this call. */

  /*
    How to think:
      "Polymorphically recursive" means that a function calls ITSELF, but with OTHER type parameters than it was called
      with itself. So find the recursive call, and ask what [A, S] are in that call:
        append[A, S ](a, l )              l: SizedList[A, S]
        append[?, ? ](a, tl)              tl: SizedList[A, S1]
      
      The elements are still A. But tl is one shorter than l, so the size is not S anymore. It is S with one Inc removed

      A concrete example makes the answer clear, so always give one. For a list with two elements, the calls are:
        append[Int, Inc[Inc[Null]]]               the first call
        append[Int, Inc[Null]]                    the recursive call
        append[Int, Null]                         the last one, for Empty
      
      Compare with a normal recursive function on List[A]. There, every call has the same A, and so it is NOT polymorphic
      recursion
  */
  // Answer:
    /*
      The polymorphically recursive call is append(a, tl) in the Cons case (marked above)

      The first type parameter is instantiated to the same A as in the outer call, because the type of the elements does
      not change. The second type parameter is instantiated to the size of the tail. In this case l is a Cons, so
      S = Inc[S1] for some type S1, and tl has the type SizedList[A, S1]. So the call is append[A, S1](a, tl): the size
      parameter is S with one Inc removed.

      For example, if we call append[Int, Inc[Inc[Null]]], then the recursive call is append[Int, Inc[Null]], and the
      next one is append[Int, Null]. The type paramter is different in each call, so the recursion is polymorphic.
    */ 



  /* Q11. (10%) Revisit the ADT definition of `SizedList` in the beginning of
   * this section. For *each* of the type parameters of the `SizedList` type
   * constructor state whether the constructor is invariant, covariant, or
   * contravariant in the parameter.
   *
   * Then give one example of correct type refinement here, substitute concrete
   * types for type variables, and two incorrect examples of type refinements
   * (so two examples of concrete `SizedList` types that do not refine each
   * other).  Each example should violate the variance of exactly one type
   * parameter. */ 

  /*
    How to think:
      Step 1, find the variance. You read it directly from the definition:
        enum SizedList[+A, S]
        
        +A      covariant             the subtyping goes the SAME way
        -A      contravariant         the subtyping goes the OPPOSITE way
        A       invariant             the types must be EXACTLY the same

      So A is covariant and S (no sign) is invariant.

      Step 2, the examples. "Refines" means "is a subtype of", written <: . First choose two simple types where you know
      the answer. Int <: AnyVal is a good choice, and so is Null <: Any.
        correct:                change A in the right direction, keep S the same
        wrong because of A:     A in the wrong direction, keep S the same
        wrong because of S:     Keep A the same, change S

      "Violate the variance of exactly ONE type parameter" means that the other parameter must be the same on both sides.
      Otherwise nobody can see which one is the reason.

      TRAP:
        In the S example, choose two sizes that ARE subtypes, such as Null <: Any. With Null and Inc[Null] it is also
        wrong, but it would be wrong for covariant a S too, so it does not show that S is invariant.

      This line compiles only if the first type is a subtype of the second one:
        summon[SizedList[Int, Null] <:< SizedList[AnyVal, Null]]
  */
  // Answer:
    /*
      SizedList is covariant in A (it is declared with +) and invariant in S (it has no variance annotation). It is not
      contravariant in any parameter.

      Correct refinement:
        SizedList[Int, Inc[Null]] <: SizedList[AnyVal, Inc[Null]]
        Int <: AnyVal, A is covariant, and S is the same on both sides.
      
      Incorrect refinement, violates the variance of A:
        SizedList[AnyVal, Inc[Null]] <: SizedList[Int, Inc[Null]]
        S is the same, but AnyVal is not a subtype of Int. This direction would only be allowed if A was contravariant.

      Incorrect refinement, violates the variance of S:
        SizedList[Int, Null] <: SizedList[Int, Any]
        A is the same, and Null <: Any, but S is invariant, so the second parameter must be exactly the same type.
    */
 
end SizedLists
