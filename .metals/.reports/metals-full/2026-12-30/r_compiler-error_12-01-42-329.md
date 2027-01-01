error id: 0EC2A7981CEB90F314281D633743FB0C
file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/15-old-exams/2024/Exam.scala
### java.lang.NullPointerException: Cannot invoke "dotty.tools.dotc.parsing.Scanners$Region.commasExpectedInEnclosing()" because the return value of "dotty.tools.dotc.parsing.Scanners$Indented.outer()" is null

occurred in the presentation compiler.



action parameters:
uri: file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/15-old-exams/2024/Exam.scala
text:
```scala
/* Final Exam: Advanced Programming, by Andrzej Wąsowski IT University
 * of Copenhagen, Autumn 2024: 06 January 2025
 *
 * The exam consists of 12 questions to be solved within 4 hours.
 * Solve the tasks in the file 'Exam.scala' (this file).
 *
 * You can use all functions provided in the included files,  as well as
 * functions that we implemented in the course. If the source is missing in
 * this folder, you can add it to this file (so that things compile on our
 * side). You can use the standard library functions as well. Staying closer
 * to the course API is likely to yield nicer solutions.
 *
 * You can access any static written materials, printed and online, but you
 * are not allowed to communicate with anybody or with anything (bots).
 * Using GitHub copilot, ChatGPT and similar language models during the exam
 * is not allowed. By submitting you legally declare to have solved the
 * problems alone, without communicating with anybody, and not using
 * language models.
 *
 * Do not modify this file in other ways than answering the questions or
 * adding imports and source of needed functions. Do not reorder the
 * answers, and do not remove question numbers or comments from the file.
 *
 * Submit this file and only this file to LearnIT. Do not convert to
 * any other format than .scala. Do not submit the entire zip archive.
 * The only accepted file format is '.scala'.
 *
 * Keep the solutions within 80 character columns to make grading easier.
 *
 * The answers will be graded manually. We focus on the correctness of
 * ideas, the use of concepts, clarity, and style. We will use undisclosed
 * automatic tests during grading, but not to compute the final grade, but
 * to help us debug your code.
 *
 * We do require that your hand-in compiles.  The directory has a project
 * setup so compilation with scala-cli shall work out-of-the-box. If you
 * cannot make a fragment compile, put your solution in a comment, next to
 * the three question marks. We will grade the solutions in comments as
 * well.
 *
 * We will check whether the file compiles by running
 *
 *    scala-cli compile .
 *
 * Hand-ins that do not compile will automatically fail the exam.
 *
 * There is a skeletong test file in the bundle, that you can use to test
 * your solutions.  It does not contain any useful tests. It is just there
 * to get you started with testing faster.
 *
 * We do not recommend writing and running tests if you are pressed for
 * time. It is a good idea to run and test, if you have time.  The tests
 * should not be handed in.  We only grade the answers to questions below.
 *
 * Good luck!
 **/

package adpro

import org.scalacheck.{Arbitrary, Gen, Prop}
import Arbitrary.*, Prop.*
import org.scalactic.TripleEquals.*

import adpro.lazyList.LazyList
import adpro.state.*

object Good:

  /* QUESTION 1 ######################################################
   *
   * Implement a function `goodPairs` that checks whether all pairs of
   * consecutive elements in a list satisfy a predicate. Choose the
   * right higher order function for the task. If you can't solve this
   * with higher order functions, using recursion still makes sense,
   * even if for less points.
   */

  /*
  How to think:
    Clue words: "all pairs of consecutive elements".
    - "all ... satisfy a predicate" -> forAll
    - "consecutive"                 -> zip the list with its own tail

    Draw a small example first:
      l           = 1, 2, 3, 4
      l.drop(1)   = 2, 3, 4
      zipped      =(1,2), (2,3), (3,4)    <- the consecutive pairs 

      zip stops when the shorter list ends, so the last element does not get a partner. That is exactly what we want

      Then fit the types together. After zip we have List[(A, A)], so forAll wants a function [(A, A)] => Boolean, taking
      ONE pair. But 'good' takes TWO arguments. 'good.tupled' converts between the two.

      Edge cases: always try the empty list and a list of one element. Both give no pairs, and forAll on an empty list
      is true. We use drop(1) and not tail, because Nil.tail throws an exception.

      Why not foldRight? It works, but a fold sees one element at a time, so you would have to carry the neighbor along in
      the accumulator. Use a fold only when no more specific function fits.

      If you get stuck, write the recursive verision (fewer points, but still points):

        l match
          case a :: b :: t => good(a, b) && goodPairs(b :: t, good)
          case _           => true

      Note 'b :: t' in the recursive call: b must stay, because it is also the first element of the next pair.

  */

  def goodPairs [A] (l: List[A], good: (A,A) => Boolean): Boolean =
    l.zip(l.drop(1)).forall(good.tupled)




  /* QUESTION 2 #####################################################
   *
   * Recall the functions  curry and uncurry from the course (week 1).
   * In this exercise we use the standard library counterparts,
   * `curried` and `uncurried` see these docs (if you don't recall
   * them):
   *
   * https://scala-lang.org/api/3.4.2/scala/Function$.html#uncurried-d4
   * https://scala-lang.org/api/3.4.2/scala/Function2.html#curried-0
   *
   * Use the right one of these functions to produce a function
   * `goodPairsCurried` by transforming goodPairs programmatically,
   * without writing it from scratch. The expected type is given below.
   *
   * This question can be solved even if you did not answer Q1. Just
   * assume you have the solution for Q1.
   */

  /*
  How to think: 
    Put the type you HAVE above the type you WANT.

      have: (List[A], (A, A) => Boolean) => Boolean
      want: List[A] => ((A, A) => Boolean) => Boolean

    The comma between the two arguments became an arrow. That is currying, so we need 'curried'. (The other
    way, from arrow to comma, is 'uncurried').

    Only the outer level changes. 'good' still has type (A, A) => Boolean in both lines, so we leave it alone here.
    That is what questions 3 and 4 are for.

    'goodPairs' is a method (def), and 'curried' is defined on function values. Scala 3 turns the method into a function
    value by itself when we write '.curried' after it. We write [A] explicitly, so that Scala does not have to guess the 
    type parameter.

    "Programmatically, without writing it from scratch" means that the answer l => good => goodPairs(l, good) is not what
    they ask for, even though it has the right type.
  */

  def goodPairsCurried[A]: List[A] => ((A,A) => Boolean) => Boolean =
    goodPairs[A].curried



  /* QUESTION 3. #####################################################
   *
   * Now Implement function curriedNested that takes a higher order
   * function with the first argument being an uncurried binary
   * function and curries the first argument. See the type
   * specification below.
   *
   * This question can be solved even if you did not answer the
   * previous questions.
   */


  /*
    How to think:
      There are no concrete types here, only A, B, C and D. Then there is almost always just one sensible answer, and the
      types lead you to it. This is called "following the types":
        1. The result is a function that takes an A => B => C. So start by writing: g => ....         g: A => B => C
        2. We must return a D. The only thing that makes a D is f. So write     g => f(...)
        3. f wants an (A, B) => C, but we have g: A => B => C. From arrow to comma is 'uncurried': 
          g => f(Function.uncurried(g))
      
      It may look backwards that a function named 'curriedNested' calls UNcurried. The reason is that we change the 
      ARGUMENT of f. The caller gives us something curried, and we must translate it back to the uncurried form that
      f understands.

      Without the library function you can write the same thing as g => f((a, b)) => g(a)(b)

  */
  def curriedNested [A, B, C, D] (f: ((A,B) => C) => D)
    : (A => B => C) => D = 
      g => f(Function.uncurried(g))




  /* QUESTION 4 ######################################################
   *
   * Create a function goodPairsHotCurry where both the top-level
   * function and the first argument are curried. Do not implement the
   * function from scratch but use curriedNested and standard library
   * functions to transform `goodPairs`.
   *
   * This question can be solved even if you did not answer the
   * previous questions.
   */


  /*
    How to think:
      Again, compare the types, and look at what you already built:
        goodPairsCurried: List[A] => ((A, A) => Boolean) => Boolean
        want:             List[A] => (A => A => Boolean) => Boolean

      The List[A] part is the same. Only the part after it differs, and that difference is exactly what curriedNested
      does:
        curriedNested: (((A,B) => C) => D) => ((A => B => C) => D) with B = A, C = Boolean, D = Boolean
      
      So: Take the list, call goodPairsCurried with it, and send the result through curriedNested. "First one function, 
      then another" is function composition, so we could also write
        goodPairsCurried[A].andThen(curriedNested)
      
      The version with 'l =>' below does the same and is easier to read.

      Questions that build on each other (Q1 to Q4) nearly always want you to reuse the earlier answers. You can do so 
      even if an earlier one is still ???, because it only has to compile
  */

  def goodPairsHotCurry[A]: List[A] => (A => A => Boolean) => Boolean =
    l => curriedNested(goodPairsCurried(l))

end Good



object MultivariateUniform:

  import pigaro.*
  import adpro.monad.*

  /* QUESTION 5 #####################################################
   *
   * Recall our probabilistic programming library Pigaro.  We want to show
   * that Pigaro's `Dist` type constructor is a monad. Provide evidence (a
   * given, an instance) of Monad for Dist.
   */

  /*
    How to think:
      "Provide evidence", "show that x is a monad", "give an instance" all mean the same: write a 'given'. 

      Recipe that works for every monad instance:
        1. Open Monad.scala and find what is ABSTRACT, i.e. what has no implementation. Here that is 'unit', 'flatMap'
        and 'map' do have default implementation, but they are defined with each other (flatMap uses map, map uses 
        flatMap), so you must override one of them. Otherwise they call each other forever. Pick flatMap.
        2. Copy an existing instance, for example optionMonad, and change the type.
        3. unit: "how do i put ONE value into this type, with nothing else going on?" For List it is List(a), for Option
        it is Some(a). For a distribution it is the one that ALWAYS gives a: Dirac(a), which you find at the bottom of 
        Dist.scala.
        4. flatMap: the type nearly always has its own, so just call it


        We write Monad[Dist] and not Monad[Dist[A]], because Monad takes a type constructor (F[_]): a type that still 
        misses its argument.

        'fa.flatMap(f)' is not an infinite loop. Dist has its own method flatMap and a type's own methods win over 
        extension methods. 
  */

  given distMonad: Monad[Dist] with
    def unit[A] (a: => A): Dist[A] = Dirac(a)
    extension [A] (fa: Dist[A])
      override def flatMap[B] (f: A => Dist[B]): Dist[B] =
        fa.flatMap(f)


 /* QUESTION 6 #####################################################
  *
  * Implement a function `multUni`  that represents a product of
  * n identical uniform distributions, where n is its first argument.
  * A single sample from this distribution is a list of size n.
  *
  * def multUni (n: Int, values: T*): Dist[List[T]]
  *
  * You likely need to use the fact that Dist is a monad. If you do so
  * you should ensure that the function signature enforces this
  * requirement on the caller. Questions 5 and 6 are conceptually
  * related, but this one can be answered without answering Q5.
  */

  /*
    How to think:
      Look at the type we want; Dist[List[T]]. One uniform distribution is a Dist[T]. So we must go:
        n copies of Dist[T] -> Dist[List[T]]
      
      "Many F[A] into one F[List[A]]" is a pattern to know by heart:
        sequence    you have a List[F[A]]
        traverse    you have a List[A] and a function A => F[B]
        replicateM  you have ONE F[A] and want to repeat it n times

      We repeat the same distribution n times, so it is replicateM. The same answer with sequence would be
        summon[Monad[Dist]].sequence(List.fill(n)(Pigaro.uniform(values*)))

      Next clue: "ensure that the function signature enforces this requirement on the caller". When a question says that the
      signature, or the type checker, must enforce something, add a 'using' parameter. Now nobody can call multUni without
      a Monad[Dist]. 'summon' gets hold of that instance so that we can use it. 

      This also explains why Q6 can be solved without Q5: We only ask for the instance here, and it is the caller who must
      have it.

      'values: T*' means "any number of T". To pass them on to another function htat also takes T*, write 'values*'.
  */
  // given in the exam but should change the signature as the exercise states
  //def multUni[T] (n: Int, values: T*): Dist[List[T]] = ???

  def multUni[T] (n: Int, values: T*) (using Monad[Dist]): Dist[List[T]] = 
    summon[Monad[Dist]].replicateM(n, Pigaro.uniform(values*))

end MultivariateUniform



object Gens:

  /* QUESTION 7 ######################################################
   *
   * Imagine we are writing some tests for a function that takes a value of
   * type Either[A,B] as an input, for some unknown types A and B (type
   * parameters).  We do not have access to any Arbitrary[A] and
   * Arbitrary[B] instances. Instead, we have access to Arbitrary[Option[A]]
   * and Arbitrary[Option[B]] instances.
   *
   * Write a function genEither[A,B] that returns a value of
   * Gen[Either[A,B]] using the Arbitrary[Option[A]] and
   * Arbitrary[Option[B]]. Your implementatation needs to ensure that the
   * arbitraries are available in the scope of the function (the type
   * checker must check for their existance).
   *
   * We are working with the scalacheck library here, so we use
   * org.scalacheck.Gen and org.scalacheck.Arbitrary, not the book's Gen.
   *
   * A direct recursion is allowed and will award maximum points in this
   * exercise. Non-recusive solutions are also possible.
   */


  /*
    How to think:
      Step 1; the signature. "The type checker must check for their existence" is the same clue as in Q6: add 'using' 
      parameters. We need one for Option[A] and one for Option[B]. Then 'arbitrary[Option[A]]' gives us a 
      Gen[Option[A]].

      Step 2; compare what we have with what we want:
        have: Gen[Option[A]] and Gen[Option[B]]
        want: Gen[Either[A, B]]

      An A should become a Left and a B should become a Right. We have an Option inside a Gen, so we need two maps: the
      outer one goes into the Gen, the inner one goes into the Option. 

      Now 'left' and 'right' have the same type, and Gen.oneOf can pick one of them at random.

      Step 3; get rid of the Option, It can be None, and then we have no value to put in the Either. A generator cannot
      give up, so we try again by calling genEither. That is the "direct recursion" that the question allows.

      Why flatMap and not map in the last step? Look ar what the cases return. 'Gen.const(e)' and 'genEither' are both 
      Gens. If the function returns something that is already a Gen, use flatMap. With map we would get a Gen[Gen[...]].

      (If both arbitraries ONLY gave None, this would never stop. There is no way around that, because then no A or B 
      exists to return.)
  */
  // what we got in the exam, but changes the signature
  //def genEither[A,B]: Gen[Either[A,B]] = ???
  def genEither[A,B] (using Arbitrary[Option[A]], Arbitrary[Option[B]]) : Gen[Either[A,B]] = 
    val left: Gen[Option[Either[A,B]]] = arbitrary[Option[A]].map {oa => oa.map {a => Left(a)}}
    val right: Gen[Option[Either[A,B]]] = arbitrary[Option[B]],noa

end Gens



object IntervalParser1:

  import adpro.parsing.*
  import adpro.parsing.Sliceable.*

  /* QUESTION 8 ######################################################
   *
   * Implement a parser that accepts a single integer from a closed
   * interval between low and high.
   *
   *    intBetween(low: Int, high: Int): Parser[Option[Int]]*
   *
   * The parser always succeeds. It returns Some(n) if it parses an integer
   * n. It returns None, if the integer is not in the interval.
   *
   * Use the parser combinator library developed in the course. You may want
   * to use a concrete parser implemetnation. The parser `Sliceable` is
   * included in the exam project.
   */

  def intBetween (low: Int, high: Int): Parser[Int] = ???

end IntervalParser1



object IntervalParser2:

  import adpro.parsing.*

  /* QUESTION 9 #####################################################
   *
   * Notice that `intBetween` is independent of the concrete parser
   * implementation.  We can abstract over the parser type. Implement it
   * again as an extension that works for any implementation of the
   * `Parsing` structure
   *
   * This question depends on the previous one. You need to copy your
   * answer to Q8 and generalize it to an extension of instances of
   * Parsers. Since now our parser implementation is abstract  you may
   * need to build the integer token lexer differently than in Q8 (it
   * depends a bit on which solution you proposed in Q8---you can no
   * longer use methods from Sliceable here).
   *
   * The goal is to have something like this code compile:
   *
   *  import IntervalParser2.*
   *  def f [P[+_]] (p: Parsers[ParseError, P]) =
   *    p.intBetween(0,0) ...
   *
   * HINT: The extension will be for p: Parsers[ParseError, P] for
   * some implementation of `Parsing` represented by type constructor
   * variable P[+_].
   */

  // Write your solution here (below)
  // ...

end IntervalParser2


/* QUESTION 10 ########################################################
 *
 * Implement a type class `Member[F[+_]]` that ensures that its instances
 * provide a method `contains`:
 *
 *   def contains[A] (fa: F[A], a: A): Bolean
 *
 * The intuition is that this method can be used to check whether `fa`
 * contains the element `a` (although this intuition is irrelevant for the
 * task at hand). The type class should be implemented as an abstract trait.
 */

// Add your answer here (bnlow)
// ...



/* QUESTION 11 ########################################################
 *
 * Read the following interface extracted from a railway ticketing system.
 * The question is formulated underneath.
 *
 * The train reservation system accepts payments and creates reservations.
 * Each of the four methods is commented below.  We assume this interface is
 * imperative, so most of the functions have side effects. But this does not
 * matter for the questions below.
 **/

object Trains:
  trait ReservationSystem:

    // Return paymentId if successfully charged the amount; otherwise error
    def pay (CreditCard: String, amount: Int): Either[String, String]

    // Create a reservation, returns a ticket number if successful, or an error
    def reserve (passenger: String, train: String, paymentId: String)
      : Either[String, String]

    // Confirms the validity of the payment with a broker.
    // True if the paymentId is valid
    def validate (paymentId: String): Boolean

    // Returns a set of passengers on the train (a manifest)
    def paxOnTrain (train: String): Set[String]


object FullyAbstractTrains:

  /* Design a fully abstract version of the ReservationSystem interface
   * shown above. In particular abstract away from the details of
   * representation of credit cards, amounts, error messages,passanger
   * names, train numbers, ticket numbers, and payment ids. The idea is not
   * to use String and Int types as representations in the fully abstract
   * version. Either and Boolean are still fine to use, as they do not
   * represent data here.
   *
   * Because we may be using a distributed data store, we want to abstract
   * away from the representation of sets as query results (So abstract away
   * `Set[_]` as well. Assume though that whatever representation we use for
   * query results, it is a Monad, so that map and flatMap are available,
   * and that we can check whether query results contain an element. The
   * latter requires using the solution of Q10.
   */

  // trait ReservationSystem ... // your solution here




    /* QUESTION 12 ######################################################
     *
     * We want to write some property laws for the fully abstract version of
     * the train reservation system. These tests we cannot run before the
     * implementation is concrete. But they should compile, to support
     * test-first development.
     *
     * Note that this question depends on Q10-11. There are two laws to be
     * written below.
     */

    /* Law 1. A succesful Payment produces a valid PaymentId. Note that both
     * laws have to be members in your abstract version of the train
     * reservation system, so you may need to adjust indentation here to be
     * inside the trait above.
     **/

    def law1: Prop = ???

    /* Law 2. A succesful reservation puts the passenger on the requested
     * train (relates `reserve` with `paxOnTrain`). If `reserve` succeeds
     * then paxOnTrain returns a result containing the passenger.)
     */

    def law2: Prop = ???

end FullyAbstractTrains

// vim:tw=76:cc=70

```


presentation compiler configuration:
Scala version: 3.8.4-bin-nonbootstrapped
Classpath:
<HOME>/Library/Caches/Coursier/v1/https/repo1.maven.org/maven2/org/scala-lang/scala3-library_3/3.8.4/scala3-library_3-3.8.4.jar [exists ], <HOME>/Library/Caches/Coursier/v1/https/repo1.maven.org/maven2/org/scala-lang/scala-library/3.8.4/scala-library-3.8.4.jar [exists ]
Options:





#### Error stacktrace:

```
dotty.tools.dotc.parsing.Scanners$Region.commasExpectedInEnclosing(Scanners.scala:1666)
	dotty.tools.dotc.parsing.Scanners$Region.commasExpectedInEnclosing(Scanners.scala:1666)
	dotty.tools.dotc.parsing.Scanners$Scanner.observeOutdented(Scanners.scala:727)
	dotty.tools.dotc.parsing.Parsers$Parser.statSepOrEnd(Parsers.scala:393)
	dotty.tools.dotc.parsing.Parsers$Parser.blockStatSeq$$anonfun$1(Parsers.scala:5043)
	dotty.tools.dotc.parsing.Parsers$Parser.checkNoEscapingPlaceholders(Parsers.scala:559)
	dotty.tools.dotc.parsing.Parsers$Parser.blockStatSeq(Parsers.scala:5046)
	dotty.tools.dotc.parsing.Parsers$Parser.block(Parsers.scala:3065)
	dotty.tools.dotc.parsing.Parsers$Parser.blockExpr$$anonfun$1(Parsers.scala:3057)
	dotty.tools.dotc.parsing.Parsers$Parser.enclosed(Parsers.scala:623)
	dotty.tools.dotc.parsing.Parsers$Parser.inBracesOrIndented(Parsers.scala:653)
	dotty.tools.dotc.parsing.Parsers$Parser.inDefScopeBraces(Parsers.scala:659)
	dotty.tools.dotc.parsing.Parsers$Parser.blockExpr(Parsers.scala:3055)
	dotty.tools.dotc.parsing.Parsers$Parser.simpleExpr(Parsers.scala:2874)
	dotty.tools.dotc.parsing.Parsers$Parser.$init$$$anonfun$10(Parsers.scala:2825)
	dotty.tools.dotc.parsing.Parsers$Parser.postfixExpr(Parsers.scala:2801)
	dotty.tools.dotc.parsing.Parsers$Parser.expr1(Parsers.scala:2602)
	dotty.tools.dotc.parsing.Parsers$Parser.expr(Parsers.scala:2489)
	dotty.tools.dotc.parsing.Parsers$Parser.$init$$$anonfun$9(Parsers.scala:2460)
	dotty.tools.dotc.parsing.Parsers$Parser.subPart(Parsers.scala:723)
	dotty.tools.dotc.parsing.Parsers$Parser.subExpr(Parsers.scala:2462)
	dotty.tools.dotc.parsing.Parsers$Parser.defDefOrDcl(Parsers.scala:4208)
	dotty.tools.dotc.parsing.Parsers$Parser.defOrDcl(Parsers.scala:4089)
	dotty.tools.dotc.parsing.Parsers$Parser.templateStatSeq$$anonfun$1(Parsers.scala:4946)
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