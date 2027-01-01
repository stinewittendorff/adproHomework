error id: F53FBD874BA5E454FE8D252AC7B0F9C4
file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/15-old-exams/2022/Exam.scala
### java.lang.NullPointerException: Cannot invoke "dotty.tools.dotc.parsing.Scanners$Region.commasExpectedInEnclosing()" because the return value of "dotty.tools.dotc.parsing.Scanners$Indented.outer()" is null

occurred in the presentation compiler.



action parameters:
uri: file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/15-old-exams/2022/Exam.scala
text:
```scala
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

  lazy val (p1, p2): (Int, Int) = primesApart(10).headOption,
  lazy val (p3, p4): (Int, Int) = ???


  
  /* Q4 (5%).  Explain in English how your solution uses laziness: 
   * - Name all the non-strict operators used in `primesApart` and in `primeFrom`
   * - Explain what would happen if these operators were strict instead. */

  // Write here ...


  
  /* Q5 (10%) Write a property-based test checking that for all even numbers
   * `n` such that `n <= 20` the call `primesApart(n)` generates a lazy list
   * of pairs in which the elements in the first 5 pairs are apart by `n`.
   *
   * Notice that you can still answer this question, even if you have not
   * answered questions Q3 and Q4. */

  class primesApartTest 
    extends org.scalacheck.Properties("primesApartTest"): 

    property("Elements in pairs returned by primesApart differ by n") = 
      ???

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

  // Write here ... 

  // assert(pickBetter(bigApple, smallApple) == bigApple)



  /* Q7. (10%) Make it possible to check whether one value of T is better than
   * another value of T using an infix method `betterThan` so that the
   * following assertion compiles and is satisfied. Use the `leftBetter`
   * method.
   *
   * If you do not know how to do this for any type T, it still makes sense to
   * make it possible just for the Apple type (it will give some points).
   */

  // assert(bigApple betterThan smallApple)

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

  val l1 = Cons(41, l0) 
 
  val l2 = ???


  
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

  // def third[A, S] ...



  /* Q10. (15%) Write a function `append` that adds an element to the end of the
   * List of type `Sized[A, S]` for any `A` and any `S`. Use recursion and respond to
   * the question in English below. */

  // def append[ ... ](a: ..., l: ...): ... = ???

  /* Mark the polymorphically recursive call in your solution. Describe in
   * English what the type parameters are instantiated to in this call. */

  // Write here ... 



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

  // Write here ...
 
end SizedLists

```


presentation compiler configuration:
Scala version: 3.8.4-bin-nonbootstrapped
Classpath:
<HOME>/Library/Caches/Coursier/v1/https/repo1.maven.org/maven2/org/scala-lang/scala3-library_3/3.8.4/scala3-library_3-3.8.4.jar [exists ], <HOME>/Library/Caches/Coursier/v1/https/repo1.maven.org/maven2/org/scala-lang/scala-library/3.8.4/scala-library-3.8.4.jar [exists ]
Options:





#### Error stacktrace:

```
dotty.tools.dotc.parsing.Scanners$Region.commasExpectedInEnclosing(Scanners.scala:1666)
	dotty.tools.dotc.parsing.Scanners$Scanner.observeOutdented(Scanners.scala:727)
	dotty.tools.dotc.parsing.Parsers$Parser.statSepOrEnd(Parsers.scala:393)
	dotty.tools.dotc.parsing.Parsers$Parser.templateStatSeq$$anonfun$1(Parsers.scala:4951)
	dotty.tools.dotc.parsing.Parsers$Parser.checkNoEscapingPlaceholders(Parsers.scala:559)
	dotty.tools.dotc.parsing.Parsers$Parser.templateStatSeq(Parsers.scala:4954)
	dotty.tools.dotc.parsing.Parsers$Parser.$anonfun$48(Parsers.scala:4822)
	dotty.tools.dotc.parsing.Parsers$Parser.enclosed(Parsers.scala:623)
	dotty.tools.dotc.parsing.Parsers$Parser.inBracesOrIndented(Parsers.scala:653)
	dotty.tools.dotc.parsing.Parsers$Parser.inDefScopeBraces(Parsers.scala:659)
	dotty.tools.dotc.parsing.Parsers$Parser.templateBody(Parsers.scala:4822)
	dotty.tools.dotc.parsing.Parsers$Parser.templateBodyOpt(Parsers.scala:4815)
	dotty.tools.dotc.parsing.Parsers$Parser.template(Parsers.scala:4792)
	dotty.tools.dotc.parsing.Parsers$Parser.templateOpt(Parsers.scala:4804)
	dotty.tools.dotc.parsing.Parsers$Parser.objectDef(Parsers.scala:4379)
	dotty.tools.dotc.parsing.Parsers$Parser.tmplDef(Parsers.scala:4335)
	dotty.tools.dotc.parsing.Parsers$Parser.defOrDcl(Parsers.scala:4095)
	dotty.tools.dotc.parsing.Parsers$Parser.topStatSeq(Parsers.scala:4886)
	dotty.tools.dotc.parsing.Parsers$Parser.topstats$1(Parsers.scala:5082)
	dotty.tools.dotc.parsing.Parsers$Parser.topstats$1(Parsers.scala:5076)
	dotty.tools.dotc.parsing.Parsers$Parser.compilationUnit$$anonfun$1(Parsers.scala:5087)
	dotty.tools.dotc.parsing.Parsers$Parser.checkNoEscapingPlaceholders(Parsers.scala:559)
	dotty.tools.dotc.parsing.Parsers$Parser.compilationUnit(Parsers.scala:5092)
	dotty.tools.dotc.parsing.Parsers$Parser.parse(Parsers.scala:207)
	dotty.tools.dotc.parsing.Parser.parse$$anonfun$1(ParserPhase.scala:32)
	scala.runtime.function.JProcedure1.apply(JProcedure1.java:15)
	scala.runtime.function.JProcedure1.apply(JProcedure1.java:10)
	dotty.tools.dotc.core.Phases$Phase.monitor(Phases.scala:539)
	dotty.tools.dotc.parsing.Parser.parse(ParserPhase.scala:40)
	dotty.tools.dotc.parsing.Parser.$anonfun$2(ParserPhase.scala:52)
	scala.collection.Iterator$$anon$6.hasNext(Iterator.scala:495)
	scala.collection.Iterator$$anon$9.hasNext(Iterator.scala:597)
	scala.collection.immutable.List.prependedAll(List.scala:156)
	scala.collection.immutable.List$.from(List.scala:681)
	scala.collection.immutable.List$.from(List.scala:681)
	scala.collection.IterableOps$WithFilter.map(Iterable.scala:906)
	dotty.tools.dotc.parsing.Parser.runOn(ParserPhase.scala:51)
	dotty.tools.dotc.Run.runPhases$1$$anonfun$1(Run.scala:380)
	scala.runtime.function.JProcedure1.apply(JProcedure1.java:15)
	scala.runtime.function.JProcedure1.apply(JProcedure1.java:10)
	scala.collection.ArrayOps$.foreach$extension(ArrayOps.scala:1324)
	dotty.tools.dotc.Run.runPhases$1(Run.scala:373)
	dotty.tools.dotc.Run.compileUnits$$anonfun$1$$anonfun$2(Run.scala:420)
	dotty.tools.dotc.Run.compileUnits$$anonfun$1$$anonfun$adapted$1(Run.scala:420)
	scala.Function0.apply$mcV$sp(Function0.scala:42)
	dotty.tools.dotc.Run.showProgress(Run.scala:482)
	dotty.tools.dotc.Run.compileUnits$$anonfun$1(Run.scala:420)
	dotty.tools.dotc.Run.compileUnits$$anonfun$adapted$1(Run.scala:432)
	dotty.tools.dotc.util.Stats$.maybeMonitored(Stats.scala:69)
	dotty.tools.dotc.Run.compileUnits(Run.scala:432)
	dotty.tools.dotc.Run.compileSources(Run.scala:319)
	dotty.tools.dotc.interactive.InteractiveDriver.run(InteractiveDriver.scala:180)
	dotty.tools.pc.CachingDriver.run(CachingDriver.scala:56)
	dotty.tools.pc.WithCompilationUnit.<init>(WithCompilationUnit.scala:29)
	dotty.tools.pc.SimpleCollector.<init>(PcCollector.scala:362)
	dotty.tools.pc.PcSemanticTokensProvider$Collector$.<init>(PcSemanticTokensProvider.scala:60)
	dotty.tools.pc.PcSemanticTokensProvider.Collector$lzyINIT1(PcSemanticTokensProvider.scala:60)
	dotty.tools.pc.PcSemanticTokensProvider.Collector(PcSemanticTokensProvider.scala:60)
	dotty.tools.pc.PcSemanticTokensProvider.provide(PcSemanticTokensProvider.scala:83)
	dotty.tools.pc.ScalaPresentationCompiler.semanticTokens$$anonfun$1(ScalaPresentationCompiler.scala:175)
	scala.meta.internal.pc.CompilerAccess.withSharedCompiler(CompilerAccess.scala:149)
	scala.meta.internal.pc.CompilerAccess.$anonfun$1(CompilerAccess.scala:93)
	scala.meta.internal.pc.CompilerAccess.onCompilerJobQueue$$anonfun$1(CompilerAccess.scala:210)
	scala.meta.internal.pc.CompilerJobQueue$Job.run(CompilerJobQueue.scala:153)
	java.base/java.util.concurrent.ThreadPoolExecutor.runWorker(ThreadPoolExecutor.java:1090)
	java.base/java.util.concurrent.ThreadPoolExecutor$Worker.run(ThreadPoolExecutor.java:614)
	java.base/java.lang.Thread.run(Thread.java:1474)
```
#### Short summary: 

java.lang.NullPointerException: Cannot invoke "dotty.tools.dotc.parsing.Scanners$Region.commasExpectedInEnclosing()" because the return value of "dotty.tools.dotc.parsing.Scanners$Indented.outer()" is null