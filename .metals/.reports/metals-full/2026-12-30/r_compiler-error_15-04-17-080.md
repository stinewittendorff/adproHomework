error id: 0EC2A7981CEB90F314281D633743FB0C
file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/15-old-exams/2023/Exam.scala
### java.lang.NullPointerException: Cannot invoke "dotty.tools.dotc.parsing.Scanners$Region.commasExpectedInEnclosing()" because the return value of "dotty.tools.dotc.parsing.Scanners$Indented.outer()" is null

occurred in the presentation compiler.



action parameters:
uri: file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/15-old-exams/2023/Exam.scala
text:
```scala
/* Final Exam: Advanced Programming, by Andrzej Wąsowski
 * IT University of Copenhagen, Autumn 2023: 05 January 2024
 *
 * The exam consists of 9 questions to be solved within 4 hours.
 * Solve the tasks in the file 'Exam.scala' (this file).
 *
 * You can use all functions provided in the included files,  as well
 * as functions we implemented in the course (if the source is missing
 * in this folder, you can add it to this file, so that things compile)
 *
 * You can access any static written aids, also online, but you are
 * not allowed to communicate with anybody or with anything (bots).
 * Using GitHub copilot ChatGPT and similar large language models
 * during the exam is not allowed. By submitting you legally declare to
 * have solved the problems alone, without communicating with anybody.
 *
 * Do not modify this file in other ways than answering the questions
 * (adding imports is allowed). Do not reorder the answers, and do not
 * remove question numbers or comments from the file. 
 *
 * Submit this file and only this file to LearnIT. Do not convert to
 * any other format than .scala. Do not submit the entire zip archive.
 * The only accepted file format is '.scala'.
 *
 * Keep the solutions within 80 columns width to make grading easier.
 *
 * The answers will be graded manually. We focus on the correctness of
 * ideas, the use of concepts, clarity, and style. We will use
 * undisclosed automatic tests during grading, but not to compute the
 * final grade, but to help us debug your code.
 *
 * We do require that the file compiles.  The directory has a project
 * setup so compilation with scala-cli shall work out-of-the-box.
 * If you cannot make a fragment compile, put your solution in a
 * comment, next to the three question marks. We will grade the
 * solutions in comments as well.
 *
 * Files that do not compile will automatically fail the exam. 
 *
 * The size of the exam has been adjusted from previous years so that
 * you have time to work with the compiler. We do not recommend to run
 * and test the code if you are pressed for time. It is a good idea to
 * run and test, if you have time. 
 *
 * Good luck! */

package adpro

import org.scalacheck.{Arbitrary, Gen, Prop}
import Arbitrary.*, Prop.*
import org.scalactic.TripleEquals.*

import adpro.laziness.LazyList
import adpro.state.*

object Streaming: 

  /* QUESTION 1 ######################################################
   * Study the following recursive function. Then implement the same
   * semantics using a fold.
   */

  def fViaRec (l: LazyList[Int]): Int = 
    def doRec (l: LazyList[Int], z: Int): Int = 
      l match 
        case LazyList.Cons(hd, tl) => 
          if hd() % 2 == 1 
          then doRec(tl(), z+1) 
          else doRec(tl(), z)
        case LazyList.Empty => z

    doRec (l,0)

  /*
    How to think:
      Clue words: "recursive function" + "using a fold". You are given a recursion and must find the parts of a fold
      inside it.

      Step 1: Say in one sentence what the recursion does:
        "It counts the elements where n % 2 == 1"
      
      Step 2: Which fold? Look at the recursive calls:
        doRec(tl(), z + 1)    and     doRec(tl(), z)
      z is an ACCUMULATOR. It is updated BEFORE we continue with the tail, and it is returned as it is at the end. That
      is always foldLeft. If the function had combined the head with the RESULT of the recursive call, like 
      hd() + rec(tl()), it would be foldRight.

      Step 3: Copy the parts over, one by one:
        doRec(l, 0)                   -> the start value is 0
        case Empty => z               -> foldLeft does this for you
        case Cons, then z + 1         -> if n % 2 == 1 then z + 1
                   else z             -> else z
      
      Remember that order: foldLeft has (z, n), foldRight has (n, z). The accumulator stands on the side that the fold
      is named after.

      TRAP: "the same semantics" means the same result for EVERY input, also the strange ones. In Scala -3 % 2 is -1 not
      1. So fViaRec does not count negative odd numbers, and neither may we:
        n % 2 != 0            wrong, it counts -3
        z + (n % 2)           wrong, it subtracts 1 for -3
        n % 2 == 1            right, the same test as in fViaRec

      So copy the conditions exactly, and do not try to improve it.

      There is also a version wihout a direct fold, 
        l.filter(_ % 2 == 1).toList.size
      but the question asks for a fold, so it would cost points.
  */

  def fViaFold (l: LazyList[Int]): Int = 
    // z = how many we have counted so far, n = the current element
    l.foldLeft(0) {(z, n) => if n % 2 == 1 then z + 1 else z}

end Streaming



object Parsing:

  import adpro.parsing.*
  import adpro.parsing.Sliceable.*

  /* QUESTION 2 ######################################################
   * The following parser parses CSV (comma separated values) input
   * containing of integer numbers (and  no other types). The type of
   * values produced by a successful parse is List[List[Int]].
   *
   * Example input:
   * 1,2,3 , 5,4
   * 42,42
   *
   * Example output: 
   * List(List(1,2,3,5,4), List(42,42))
   *
   * Use this to write a parser `longestLine` of type Parser[Int] that
   * returns the maximum number of columns in the longest line in the
   * input, measured by the number of integers in the line. The parser
   * should produce Right(5) for the above example.
   */

  val WS: Parser[String] = regex("""[ \t]+""".r)
  val NL: Parser[String] = string("\n")
  val INT: Parser[Int] = 
    regex("""(\+|-)?[0-9]+""".r).map { _.toInt }

  val commaSeparatedInts: Parser[List[Int]] =
    { WS.? |* INT *| WS.? ** (string(",") |* WS.? |* INT *| WS.?).* }
      .map { (h,t) => h::t }

  lazy val parser: Parser[List[List[Int]]] =
    { commaSeparatedInts ** { ( NL |* commaSeparatedInts ) }.* }
      .map { (h,t) => h::t }

/*
  How to think:
    Clue words: "Use this to write a parser". You are NOT asked to parse anything new. 'parser' already does the hard
    work, and you only change its result.

    Put the type you HAVE above the type you WANT:
      have: Parser[List[List[Int]]]
      want: Parser[Int]
    
    Both are Parser[...], and only the inside differs. Changing the inside is 'map'. So write this first:
      parser.map {lines => ???}           lines: List[List[Int]]
    
    Now the parser part is over. What is left is a normal list problem, List[List[Int]] => Int. Use the example from the
    question:
      lines               List(List(1,2,3,5,4), List(42,42))
      lines.map(_.size)   List(5, 2)
      .max                5
    
    map or flatMap? Use flatMap only when the next PARSER depends on the result of the first one. Here we compute a plain
    Int, so it is map.

    TRAP: 'max' throws an exception on an empty list. Can it happen? No, because 'parser' ends with h::t and so there is
    always at least one line. It is good to ask yourself this about max, head and reduce. every time.

    Do not call 'run' here. The answer must be a Parser, and 'run' is only for whoever uses the parser in the end.
*/
  lazy val longestLine: Parser[Int] = 
    // the inner _.size is the number of integers in one line
    parser.map {lines => lines.map(_.size).max}



  /* QUESTION 3 ######################################################
   * Implement a parser of type Parser[Boolean] that parses a CSV
   * input and returns true if all lines have the same number of
   * elements.  It should return Right(False) for the above example.
   *
   * NB. This question does not require that you answered QUESTION 2.
   */

  /*
    How to think:
      The same type of question as Q2, so use the same first step:
        have: Parser[List[List[Int]]]
        want: Parser[Boolean]             -> parser.map{...}
      
      Then have the list problem, List[List[Int]] => Boolean: "do all lines have the same number of elements?" The sizes
      are again lines.map(_.size). How do we check that all values are equal?

      A Set removes duplicates. If all the sizes are equal, there is only one left:
        List(5, 2).toSet    Set(5, 2)     size 2    -> false
        List(4, 4).toSet    Set(4)        size 1    -> true

      Another good answer is to compare every line with the first one:
        parser.map {lines =>
          lines.forall {_.size == lines.head.size }}
      
      Here 'head' is sage, for the same reason as 'max' was in Q2

      TRAP: the parser must SUCCEED with false (Right(false)) when the lines differ. It must not fail with a parse error
      (Left). With map you get this for free, because map never makes a parser fail.

      "This question does not require that you answered QUESTION 2" is a hint that you should start from 'parser' and not
      from longestLine
  */

  val allLinesTheSame: Parser[Boolean] = 
    parser.map {lines => lines.map(_.size).toSet.size == 1}

end Parsing



object Game:

  import pigaro.*

  /* QUESTION 4 ######################################################
   * Consider the old Chinese game of rock, paper, and scissors.  Two
   * players independently and simultaneously select a move.  The
   * possible moves are Rock, Paper, and Scissors.  The winning is
   * established using the following rules:
   *
   * Rock wins against Scissors
   * Paper wins against Rock
   * Scissors win against Paper
   * Otherwise there is a draw.
   *
   * The function `winner` encodes the rules of the game, i.e. which
   * player wins in each pair of moves. `None` represents a draw.
   * Continue reading below.
   */

  enum Move:
    case Rock, Paper, Scissors

  enum Player: 
    case P1, P2

  import Move.*, Player.*

  type Result = Option[Player]

  def winner(player1: Move, player2: Move): Result = (player1, player2) match
    case (Rock, Scissors) | (Paper, Rock) | (Scissors, Paper) => Some(P1)
    case (Scissors, Rock) | (Rock, Paper) | (Paper, Scissors) => Some(P2)
    case _ => None

  /* A strategy is a distribution over the next move, so Dist[Move].
   * Create two strategies, one for Alice and one for Bob:
   * a) Alice picks Rock, Paper, and Scissors with uniform probability.
   * b) Bob Picks Rock and Paper with probability 0.5 each, and never
   * picks Scissors.
   *
   * Link to relevant documentation 
   * https://www.itu.dk/people/wasowski/ula/scala-doc/index.html */

  type Strategy = Dist[Move]

  /*
    How to think:
      Clue words: "a distribution over ...", "uniform probability", "with probability 0.5 each". You must CREATE a Dist
      from nothing, so look for a factory function in Pigaro.scala. There are only two:
        Pigaro.uniform(name)(values*)                all equally likely
        Pigaro.bernoulli(name)(p, success, failure)  two outcomes, the first with prob. p

      Alice: three values with the same probability -> uniform.

      Bob: "Rock and Paper with probability 0.5 each" is also just uniform, but over TWO values. "Never picks Scissors"
      means that we leave Scissors out of the list. For Bob this gives the same distribution:
        Pigaro.bernoulli("bob")(0.5, Rock, Paper)
      
      If the proabilities were different, for example 0.7 and 0.3, then uniform would not work and bernoulli would be 
      the answer.

      The name ("alice") is only used for printing. The moves can be written as Rock and not move.Rock because of 
      import.Move.* above.
  */

  lazy val Alice: Strategy =
    Pigaro.uniform("alice")(Rock, Paper, Scissors)

  lazy val Bob: Strategy =
    Pigaro.uniform("bob")(Rock, Paper)



  /* QUESTION 5 ######################################################
   * Implement a function that computes a result of a game given two
   * probabilistic strategies `player1` and `player2`. The function
   * shall give a probability of winning for each player, and a
   * probability of a draw as a Dist[Result].   You can use the
   * function 'winner' from above. 
   *
   * Answering QUESTION 4 is not required to answer this one.
   */

  /*
    How to think:
      Put the types next to each other. Strategy is just Dist[Move]:
        have:   Dist[Move], Dist[Move]
        have:   winner: (Move, Move) => Result
        want:   Dist[Result]
      
      Two values inside F, and a normal function that takes both of them. That is always map2, for Dist as for Option, Par,
      Gen and Parser:
        map2: (F[A], F[B]) and (A, B) => C      gives F[C]
      
      map, map2 or flatMap?
        map:      ONE distribution and a normal function
        map2:     TWO INDEPENDENT distributions and a normal function
        flatMap:  the second distribution DEPENDS on the value of the first
      
      The text says "independently and simultaneously". No player sees the move of the other, so nothing depends on anything:
      map2.

      We do not have to calculate any probabilities ourselves. The library does that when we sample.

      If you forget map2 in the exam, these two give the same result:
        (player1 -> player2).map {(m1, m2) => winner(m1, m2)}

        for
          m1 <- player1
          m2 <- player2
        yield winner(m1, m2)
      
      In the first one,   -> is Pigaro's zip: Dist[(Move, Move)].

      TRAP: use the parameters player1 and player2, not Alice and Bov. The function must work for any two strategies
  */
  def game (player1: Strategy, player2: Strategy): Dist[Result] =
    player1,



  /* QUESTION 6 ######################################################
   * Obtain a sample of 10000 outcomes and  estimate the  probability
   * that Alice is winning when playing against  Bob.  You do not have
   * to report the number, just show the code that computes it.
   *
   * The correct answer will compile even if you leave QUESTIONS 4-5 
   * unanswered.
   */
  
  given rng: spire.random.rng.SecureJava 
    = spire.random.rng.SecureJava.apply

  lazy val aliceFraction: Double = 
    ???

end Game



object RL: 

  /* QUESTION 7 ######################################################
   * The type Q below represents Q-Tables in reinforcement learning,
   * so mapping states to actions to expected rewards. The function
   * update below produces a new q-table which has been modified for
   * the given state and action, using a new value of rewards and
   * estimate.  The details of how this update happens and how it is 
   * used in learning are not relevant for us here though.
   *
   * Our goal is to test the update function, and we will be testing
   * it on the State=Int, Action=Int case. We only test an update for
   * a state and action for which the Q-table q is defined.
   *
   * The type of the specialized update is written below as
   * `IntUpdate` for convenience.  Continue reading below.
   * */

  type Q[State, Action] = Map[State, Map[Action, Double]]

  val α = 0.5
  val γ = 1.0

  def update[State, Action](q: Q[State, Action], state: State, action: Action) 
    (reward: Double, estimate: Double): Q[State, Action] = 
    val qsa   = q(state)(action)
    val value = (1.0 - α) * qsa + α * (reward + γ * estimate) /* MARK */
    val av    = q(state) + (action -> value)
    q + (state -> av)

  type IntUpdate = 
    (Q[Int, Int], Int, Int) => (Double, Double) => Q[Int, Int]

  /* We need test data. We will test on q-tables initialized with zero
   * reward values for all actions and states.  The function qZero
   * below fills a Q-table of size nStates by nActions with zeroes.
   * States are counted from 0 to nStates-1 inclusively, and actions
   * are counted from 0 to nActions-1 inclusively.
   *
   * Continue reading below.
   */

  def qZero(nStates: Int, nActions: Int): Q[Int, Int] = 
    val actionMap: Map[Int, Double] = List.fill(nActions)(0.0)
        .zipWithIndex
        .map(_.swap)
        .toMap
    List.fill(nStates)(actionMap)
      .zipWithIndex
      .map(_.swap)
      .toMap

  /* We will also test on randomly initialized qTables, which are
   * created using the Scalacheck generator below.
   * Continue reading below.
   */

  val genRewards = Gen.choose(-100, 100).map(_.toDouble)
  def qGen(nStates: Int, nActions: Int): Gen[Q[Int, Int]] = for 
    av <- Gen.listOfN[Double](nActions, genRewards)
    av1 = av.zipWithIndex
            .map(_.swap)
            .toMap
    sav = List.fill(nStates)(av1)
              .zipWithIndex
              .map(_.swap)
              .toMap
  yield sav


  abstract class NullUpdatesSpec(update: IntUpdate, name: String) 
    extends org.scalacheck.Properties(name): 

    /* Write a **scenario** test that updates a zero-initialized 2 x 3
     * q-table (States in 0,1; Actions in 0,1,2) on the position
     * (0)(0) with arguments (reward=0.0, estimate=0.0). The test
     * should check that the obtained q-table is still the same as the
     * input table (such operation does nothing interesting).
     */

    property("00 Null update on null table 2x3") = 
      ???



    /* QUESTION 8 ####################################################
     * Write a **property** test that runs on randomly initialized
     * Q-Tables of size 2 x 3. The update should be performed on any
     * position (for any state, and any action within the range
     * defined in the Q-table), not only at (0)(0) as above. 
     *
     * The `reward` argument should get the value stored in the input
     * Q-table on the updated position. The estimate argument should
     * still be zero.
     *
     * Check that the resulting table under these conditions is the
     * same as the input table.
     */

    property("01 Null update on null table 2x3") = 
      ???

  end NullUpdatesSpec

  import monocle.*
  import monocle.syntax.all.*
  import monocle.function.all.*
  import monocle.function.Index
  import monocle.PLens.lensChoice

  /* QUESTION 9 ######################################################
   * We want to rewrite the update function using lenses.  The lens
   * `lens` below, implemented using the monocle library, projects a
   * q-table at its value at position (s,a) (i.e, state and action). 
   *
   * Reimplement the function 'update' to use this lens. Note that the
   * lens is used to obtain and replace the reward value. The actual
   * update calculation (marked MARK in the update function above)
   * will not change in this implementation, only the code to access
   * and replace the value.
   *
   * Assume that we only perform an update for a state and action for
   * which the Q table is defined.
   *
   * This question can be answered independently of the previous one.
   */

  def lens[S, A](s: S, a: A): Optional[Q[S,A], Double] = 
    val l1 = summon[Index[Q[S, A], S, Map[A, Double]]].index(s)
    val l2 = summon[Index[Map[A, Double], A, Double]].index(a)
    l1.andThen(l2)
  
  def updateWithLens[State, Action] (q: Q[State, Action], s: State, a: Action)
    (reward: Double, estimate: Double): Q[State, Action] =
    ???

end RL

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