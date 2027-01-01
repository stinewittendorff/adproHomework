error id: file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/15-old-exams/2024/Exam.test.scala:SecureJava.
file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/15-old-exams/2024/Exam.test.scala
empty definition using pc, found symbol in pc: 
empty definition using semanticdb
empty definition using fallback
non-local guesses:
	 -org/scalactic/TripleEquals.spire.random.rng.SecureJava.
	 -pigaro/spire/random/rng/SecureJava.
	 -spire/random/rng/SecureJava.
	 -scala/Predef.spire.random.rng.SecureJava.
offset: 1829
uri: file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/15-old-exams/2024/Exam.test.scala
text:
```scala
/* This file is empty on purpose.   It is added, and configured if you
 * wanted to add your own tests during the exam.  It is not graded and
 * should not be submitted.
 */
package adpro

import org.scalacheck.{Gen, Arbitrary}
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Prop.{forAll, forAllNoShrink}
import org.scalacheck.Prop
import org.scalactic.TripleEquals.*
import adpro.monad.Monad
import pigaro.*


object ExamSpec
  extends org.scalacheck.Properties("exam-2024-autumn"):

  property("A test that always passes (a sanity check)") =
    forAll { (n: Int) => n == n }
  
  // Q1-4 '<=' on consectutive pairs means that the list is sorted

  property("Q1.1 goodPairs with <= means sorted") =
    forAll {(l: List[Int]) =>
      Good.goodPairs(l, _ <= _) === (l == l.sorted)}

  property("Q1.2 goodPairs holds for sorted lists") =
    forAll {(l: List[Int]) => Good.goodPairs(l.sorted, _ <= _)}

  property("Q1.3 goodPairs holds for lists with fewer than two elements") =
    forAll {(n: Int) =>
      Good.goodPairs(Nil: List[Int], (_,_) => false)
      && Good.goodPairs(List(n), (_,_) => false)}

  property("Q2 goodPairsCurried agrees with goodPairs") =
    forAll{(l: List[Int], good: (Int, Int) => Boolean) =>
      Good.goodPairsCurried(l)(good) === Good.goodPairs(l, good)}

  property("Q3 curriedNested passes the arguments in the right order") =
    forAll {(a: Int, b: Int) =>
      val f = (g: (Int, Int) => Int) => g(a,b)
      Good.curriedNested(f)(x => y => x - y) === a - b}

  property("Q4 goodPairsHotCurry agrees with goodPairs") =
    forAll {(l: List[Int], good: (Int, Int) => Boolean) =>
      Good.goodPairsHotCurry(l)(good.curried) === Good.goodPairs(l, good)}
  

  //Q5-6
  import MultivariateUniform.{multUni, given}
  given spire.random.rng.SecureJava = spire.random.rng.Secur@@eJava.apply

  property("Q5 unit always gives the same value") =
    forAll {(n: Int) =>
      summon[Monad[Dist]].unit(n).sample(10).chain.forall(_ == n)}

  property("Q6.1 a sample has size n and only the given values") =
    forAll(Gen.choose(0,6)) {(n: Int) =>
      multUni(n, 1, 2, 3).sample(20).chain.forall {l =>
        l.size == n && l.forall(List(1, 2, 3). contains)}}

  property("Q6.2 the elements of a sample are independet") =
    multUni(2, 1, 2, 3).sample(1000).chain.toSet.size === 9

end ExamSpec

// vim:cc=66

```


#### Short summary: 

empty definition using pc, found symbol in pc: 