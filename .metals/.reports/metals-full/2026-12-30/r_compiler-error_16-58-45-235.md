error id: FF124CB12FC493B84C2D9742237902A6
file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/15-old-exams/2023/Exam.test.scala
### java.lang.NullPointerException: Cannot invoke "dotty.tools.dotc.parsing.Scanners$Region.commasExpectedInEnclosing()" because the return value of "dotty.tools.dotc.parsing.Scanners$Indented.outer()" is null

occurred in the presentation compiler.



action parameters:
uri: file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/15-old-exams/2023/Exam.test.scala
text:
```scala
/* This file is empty on purpose.   It is added, and configured if you
 * wanted to add your own tests during the exam.  It is not graded and
 * should not be submitted.
 */


/*
  How to read this file:
    Every object below tests one part of the exam:
      StreamingSpec       Q1
      ParsingSpec         Q2 and Q3
      GameSpec            Q4, Q5 and Q6
      LearningSpec        Q7, Q8 and Q9

    A test always have the same shape:
      property("a name") = something that is true, if the code is right
    
    There are two kinds, and you find both in this file:
      scenario test       one fixed example, no forAll
      property test       forAll {(x: SomeType) => ... }, which runs 100 times with random values

    
    You also see different ways to say "equal":
      a == b          a plain Boolean. If it fails, you only see "Falsified".
      a === b         from scalactic. Here it works like ==.
      a ?= b          from ScalaCheck. If it fails, it prints "Expected b but got a". So: result ?= expected
      a =? b          the same, but the other way around: expected =? result

      Run with:     scala-cli test . -- -f_ or scala-cli test . (given by teacher)
*/
package adpro

import org.scalacheck.{Gen, Arbitrary}
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Prop.{forAll, forAllNoShrink}
import org.scalacheck.Prop.* 
import org.scalactic.TripleEquals.* 

import adpro.laziness.LazyList

object ExamSpec
  extends org.scalacheck.Properties("exam-2023-autumn"):

  property("A test that always passes (a sanity check)") = 
    forAll { (n: Int) => n == n }

end ExamSpec

  // Q1
  // A good recipe to copy: a normal example, an edge case (empty), a special case with a known answer, and at last a 
  // comparison with a function that we know is right.
object StreamingSpec
  extends org.scalacheck.Properties("list_____"):

    // Scenario test. The odd numbers are 1, 3, 5, 7, 7, 7, so we expect 6.
    property("00 fViaFold compiles, doesn't crash (fixed list)") =
      Streaming.fViaFold(LazyList(1, 2, 4, 3, 5, 6, 7, 8, 7, 7, 42)) === 6

    // Scenario test of the edge case. An empty list must give the start value of the fold, which is 0.
    property("01 fViaFold compiles, doesn't crash (empty list)") =
      Streaming.fViaFold(LazyList.Empty) === 0

    /*
      forAll can only make random values of a type if there is an Arbitrary for it. ScalaCheck has one for Int and List,
      but it does not know the LazyList of the course, so we must make it ourselves.

      The recipe is good to remember for the exam:
        1. take the generator of something similar            (List[A])
        2. map it to the type you need                        (LazyList[A])
        3. wrap it in Arbitrary(...) as a given

      [A: Arbitrary] means "for any A that has an Arbitrary itself". l* gives the elements of the list as seperate 
      arguments.
    */
    given arb [A: Arbitrary]: Arbitrary[LazyList[A]] =
      val genLA = summon[Arbitrary[List[A]]].arbitrary
      val genLLA = genLA.map { l => LazyList(l*)}
      Arbitrary(genLLA)
    
    // Property test. We do not know the random list, but if we multiply everything by 2, then all numbers are even, and 
    // the answer must be 0. This is a nice trick: change the input so that you know the answer.
    property("02 fViaFold compiles, doesn't crash (random list)") = 
      forAll {(l: LazyList[Int]) => Streaming.fViaFold(l); true}

    // The function from the exam test. It is the correct answer in test 04. A copy to prevent injection of broken spec
    def fViaRec (l: LazyList[Int]): Int =
      def doRec (l: LazyList[Int], z: Int): Int = 
        l match
          case LazyList.Cons(hd, tl) =>
            if hd() % 2 == 1
            then doRec(tl(), z + 1)
            else doRec(tl(), z)
          case LazyList.Empty => z
      
      doRec(l, 0)

    // The most important test for Q1: "the same semantics" means the same result for ALL lists. The random lists also 
    // have negative numbers, so this is the test that fails if you write n % 2 != 0.
    property("04 fViaFold is same as fViaRec") =
      forAll {(l: LazyList[Int]) => Streaming.fViaFold(l) ?= fViaRec(l)}

end StreamingSpec

// Question 2 and 3, the parsers.
/*
  A parser is tested by running it on a string:
    parser.run(input)     gives   Right(value)      if the parsing went well
                                  Left(error)       if it fiLED

  So the expected value must always be wrapped in Right(...).
*/

object ParsingSpec
  extends org.scalacheck.Properties("parsing____"):
  import adpro.parsing.*
  import adpro.parsing.Sliceable.* 

  /*
    Two inputs and what 'parser' should make of them. In the first one the lines have 5 and 2 numbers. In the second one
    both lines have 4. "\n" is a line break. There are extra spaces on purpose, because the parser should skip them.
  */
  val linesDifferentInp = "1,2, 3 ,5 , 4\n 42,42"
  val linesDifferentExp = List(List(1,2,3,5,4), List(42, 42))

  val linesSameInp = " 1,2,3 ,5 \n4,42,42,42"
  val linesSameExp = List(List(1,2,3,5), List(4,42,42,42))

  // Tests 00 and 01 test the parser that was GIVEN in the exaam, not yours. If they fail, you have changed something by
  // accident.

  property("00 parser behaves as spec'ed on the example #1") =
    val expected = Right(linesDifferentExp)
    val received = Parsing.parser.run(linesDifferentInp)
    received ?= expected
  
  property("01 parser behaves as spec'ed on the example #2") =
    val expected = Right(linesSameExp)
    val received = Parsing.parser.run(linesSameInp)
    received ?= expected
  
  // Q2. The longest line has 5 numbers in example 1, and 4 in example 2.
  property("03 longestLine on example #1") =
    Parsing.longestLine.run(linesDifferentInp) ?= Right(5)

  property("04 longestLine on example #2") = 
    Parsing.longestLine.run(linesSameInp) ?= Right(4)
  
  /*
    Q3. Notice Right(false) and not Left: the parsing went well, and the answer to the question "are they the same?" is
    no. We need both tests. With only one of them, a parser that always says false would pass.
  */
  property("05 allLinesTheSame on example #1") =
    Parsing.allLinesTheSame.run(linesDifferentInp) ?= Right(false)
  
  property("06 allLinesTheSame on example #2") =
    Parsing.allLinesTheSame.run(linesSameInp) ?= Right(true)

end ParsingSpec

/*
  Questions 4, 5 and 6: Probabilities
  A sample is random, so we never get exactly 0.3333. Therefore we cannot use == here. The pattern is instead:
    (estimate - expected).abs <= ε
  which means "the distance between them is at most ε".
*/

object GameSpec
  extends org.scalacheck.Properties("probabil___"):

  /* N = how many samples we take. ε = how far off the estimate may be. With 10000 samples the estimate is normally
  less than 0.02 off, so 0.05 is a safe limit, and the tests do not fail by bad luck.*/
  val N = 10000
  val ε = 0.05

  import Game.{Alice, Bob}, Game.Player.*, Game.Move.* 
  /*
  'sample' needs a random number generator as a 'using' parameter. The import above only takes the names listed in it, and
  a given must be imported or made seperatly. If you forget it, you get the error "No given instance of type ...". Used by
  samplers
  */
  given rng: spire.random.rng.SecureJava = spire.random.rng.SecureJava.apply

  //Q4, Alice: three moves, each with probability 1/3. .sample(N) gives the data, and .pr(x) is the part of it that 
  // equals x
  property("00 Alice is uniform (Rock)") =
    (Alice.sample(N).pr(Game.Move.Rock) - 0.333333).abs <= ε
  
  property("01 Alice is uniform (Paper)") = 
    (Alice.sample(N).pr(Game.Move.Paper) - 0.333333).abs <= ε

  property("02 Alice is uniform (Scissors)") = 
    (Alice.sample(N).pr(Game.Move.Scissors) - 0.333333).abs <= ε

  // Q4, Bob: Rock and Paper with probability 0.5 each.
  property("03 Bob takes Rock with half") = 
    (Bob.sample(N).pr(Game.Move.Rock) - 0.5).abs <= ε

  property("04 Bob takes Paper with half") = 
    (Bob.sample(N).pr(Game.Move.Paper) - 0.5).abs <= ε
  // Here we CAN compare exactly: something that is impossible is never in the sample, so the probability is exactly 0.
  property("05 Bob never takes Scissors") = 
    Bob.sample(N).pr(Game.Move.Scissors) ?= 0

  // Q5. The expected numbers come from counting the pairs of moves. Alice against Alice: 3 * 3 = 9 pairs, and 3 of them
  // are won by P1, 3 by P2, and 3 are a draw. So each result has probability 1/3. Some(P1) = player 1 wins, 
  // Some(P2) = player 2 wins, None = a draw.
  property("06 Alice wins against Alice #1") =
    (Game.game(Alice, Alice).sample(N).pr(Some(P1)) - 0.333333).abs <= ε

  property("07 Alice wins against Alice #2") =
    (Game.game(Alice, Alice).sample(N).pr(Some(P2)) - 0.333333).abs <= ε

  property("08 Alice draws against Alice #3") =
    (Game.game(Alice, Alice).sample(N).pr(None) - 0.333333).abs <= ε

  // Bob against Bob: 2 * 2 = 4 pairs. (Paper, Rock) is won by P1, (Rock, Paper) by P2, and the two equal pairs are a 
  //draw. That gives 1/4, 1/4 and 1/2.
  property("09 Bob wins against Bob #1") =
    (Game.game(Bob, Bob).sample(N).pr(Some(P1)) - 0.25).abs <= ε

  property("10 Bob wins against Bob #2") =
    (Game.game(Bob, Bob).sample(N).pr(Some(P2)) - 0.25).abs <= ε

  property("11 Bob draws against Bob #3") =
    (Game.game(Bob, Bob).sample(N).pr(None) - 0.5).abs <= ε

  // Q6. Alice wins in (Paper, Rock) and (Scissors, Paper). That is 2 of the 3 * 2 = 6 pairs, so 1/3.
  property("12 aliceFraction still 1/3") =
    (Game.aliceFraction - 0.33333).abs <= ε

  // Compares your number with a new sample. Both are estimates, so they are close to each other but not equal.
  property("13 aliceFraction same as obtained from game") =
    (Game.aliceFraction - Game.game(Alice, Bob).sample(N).pr(Some(P1))).abs <= ε

end GameSpec

// ##### QUESTIONS 7, 8 AND 9: Q-tables ##################################
// The first part tests YOUR TESTS from Q7 and Q8. The second part tests
// updateWithLens from Q9.
//
// How do you test a test? A good test must
//    - pass when the code is right       [positive]
//    - fail when the code is wrong       [NEGATIVE]
// So the teacher runs your tests on the correct update, and also on two
// versions with a mistake put in on purpose. They are called mutants.
object LearningSpec
  extends org.scalacheck.Properties("learning_"):

  // Q RL TODO

  import monocle.*
  import monocle.syntax.applied.*
  import monocle.{Lens, Optional}

  // Mutant 1: the correct update with + 0.01 at the end of `value`.
  // It is always wrong, so already the simple test from Q7 finds it.
  // violates property 00 and 01
  def updateMutant00(q: RL.Q[Int, Int], state: Int, action: Int) 
    (reward: Double, estimate: Double): RL.Q[Int, Int] = 
    val qsa   = q(state)(action)
    val value = (1.0 - RL.α) * qsa + RL.α * (reward + RL.γ * estimate) + 0.01
    val av    = q(state) + (action -> value)
    q + (state -> av)

  // Mutant 2: only wrong when the reward is not 0, or when the position is
  // not (0)(0). The test from Q7 cannot see it, because it only looks at
  // (0)(0) with reward 0. The test from Q8 must find it. This shows why
  // random positions and random tables are better than one example.
  // violates property 01 without violating property 00
  def updateMutant01(q: RL.Q[Int, Int], state: Int, action: Int) 
    (reward: Double, estimate: Double): RL.Q[Int, Int] = 
    val err   = if reward != 0.0 || state + action > 0 then 0.01 else 0.0
    val qsa   = q(state)(action)
    val value = (1.0 - RL.α) * qsa + RL.α * (reward + RL.γ * estimate) + err
    val av    = q(state) + (action -> value)
    q + (state -> av)

  // [positive]: make an object of your NullUpdatesSpec with the correct
  // update, and take over all its properties. They must pass.
  // This is why the class has `update` as a parameter. If you write
  // RL.update inside your test, the mutants are never tested.
  // Run the student tests on the correct implementation
  private val solutionSpec = 
    new RL.NullUpdatesSpec(RL.update, "\b#correct#") {}
  for ((n,p) <- solutionSpec.properties) 
    property(n.replace("#correct#", "") + " [positive]") = p


  // Turns a test around: it passes when the original test did NOT pass.
  def negate (r: Result): Prop = 
    (r.status !== True) && (r.status !== Proof)

  // [NEGATIVE]: .properties(0) is your first test (Q7), run on mutant 1.
  // .properties(1) is your second test (Q8), run on mutant 2. Both should
  // fail, and `negate` turns that into a pass. When you see red #IGNORE#
  // lines in the output, they come from here, and they should be there.
  // Run the student tests on a mutated implementation (fault injection)
  private val (n00, p00) = new RL.NullUpdatesSpec(updateMutant00, "\b#IGNORE#") {}
      .properties(0)
  property(n00.replace("#IGNORE#", "") + " [NEGATIVE]") = p00.flatMap(negate) 

  private val (n01, p01) = new RL.NullUpdatesSpec(updateMutant01, "\b#IGNORE#") {}
      .properties(1)
  property(n01.replace("#IGNORE#", "") + " [NEGATIVE]") = p01.flatMap(negate)



  // From here on it is Q9, updateWithLens.
  type State = Int
  type Action = Int

  val NoOfActions: Action = 2
  val NoOfStates: State = 3

  // Generators for a legal action and a legal state. Gen.choose includes both
  // ends, and we count from 0, so the last one is nActions-1.
  // A random Int would nearly always be a key that is not in the table.
  def actG(nActions: Int = NoOfActions) = 
    Gen.choose(0, nActions-1)

  def staG(nStates: Int = NoOfStates) = 
    Gen.choose(0, nStates-1)

  // A table with only zeroes: 3 states and 2 actions.
  val q0 = RL.qZero(NoOfStates, NoOfActions)

  // Does it run at all? A missing key or a wrong .get would crash here.
  property("02 new update doesn't crash on q0") = 
    RL.updateWithLens[State, Action](q0, 0, 0)(0.0, 0.0)
    true

  // The same idea as your test in Q7, but with updateWithLens.
  property("03 null update on qZero") = 
    val qL = RL.updateWithLens[State, Action](q0, 0, 0)(0.0, 0.0) 
    qL =? q0

  // One forAll inside another. The outer one has types (reward: Double), so
  // ScalaCheck picks any value. The inner one has generators (staG(),
  // actG()), because only some values are legal.
  property("04 random new update doesn't crash on q0") = 
    forAll { (reward: Double, estimate: Double) => 
      forAll (staG(), actG()) { (state, action) => 
        RL.updateWithLens(q0, state, action)(reward, estimate)
        true
      }
    }

  // The best kind of test for a "rewrite" question: run the old and the new
  // function on the same input and check that they agree. It is the same
  // idea as test 04 for Q1.
  property("05 new update is same as old on q0") =
    forAll { (reward: Double, estimate: Double) => 
      forAll(staG(), actG()) { (state, action) =>
        val qL = RL.updateWithLens(q0, state, action)(reward, estimate)
        val qU = RL.update(q0, state, action)(reward, estimate)
        qL ?= qU
      }
    }


  // Now random tables too, built with qGen from the exam. As a given
  // Arbitrary, it lets us write forAll { (q: RL.Q[State, Action], ...) }.
  given qG: Arbitrary[RL.Q[State, Action]] = 
    Arbitrary(RL.qGen(2*NoOfActions, 2*NoOfStates))

  // n = the number of states, m = the number of actions. They are read from
  the table itself, so that state and action always fit to it.
  // forAllNoShrink shows the original values if the test fails.
  property("06 random update doesn't crash on qGen") = 
    forAll { (q: RL.Q[State, Action], reward: Double, estimate: Double) => 
      val m = q(0).size
      val n = q.size
      forAllNoShrink (staG(n), actG(m)) { (state, action) =>
        RL.updateWithLens[State, Action](q, state, action)(reward, estimate)
        true
      }
    }

  // An update must change a value, and not add a new state or action. && combines two checks into one test. Both must 
  // be true.
  property("07 random update doesn't change size, qGen") = 
    forAll { (q: RL.Q[State, Action], reward: Double, estimate: Double) => 
      val m = q(0).size
      val n = q.size
      forAllNoShrink (staG(n), actG(m)) { (state, action) =>
        val qU = RL.updateWithLens[State, Action](q, state, action)(reward, estimate)
        (qU.size ?= n) && (qU(0).size ?= m)
      }
    }

  // The most important test for Q9: old and new agree, now on random tables. It compares the row of the state that was
  // updated.
  property("08 new update same as old, on random Q") = 
    forAll { (q: RL.Q[State, Action], reward: Double, estimate: Double) => 
      val m = q(0).size
      val n = q.size
      forAll (staG(n), actG(m)) { (state, action) =>
        val qL = RL.updateWithLens[Int, Int](q, state, action)(reward, estimate)
        val qU = RL.update[Int, Int](q, state, action)(reward, estimate)
        qL(state) =? qU(state)
      }
    }

end LearningSpec

object NullUpdatesSpecObj
  extends RL.NullUpdatesSpec(update = RL.update, "studentrl") {}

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
	dotty.tools.dotc.parsing.Parsers$Parser.templateOpt(Parsers.scala:4800)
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