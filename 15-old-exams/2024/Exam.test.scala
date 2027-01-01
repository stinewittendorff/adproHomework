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
import adpro.parsing.*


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
  given spire.random.rng.SecureJava = spire.random.rng.SecureJava.apply

  property("Q5 unit always gives the same value") =
    forAll {(n: Int) =>
      summon[Monad[Dist]].unit(n).sample(10).chain.forall(_ == n)}

  property("Q6.1 a sample has size n and only the given values") =
    forAll(Gen.choose(0,6)) {(n: Int) =>
      multUni(n, 1, 2, 3).sample(20).chain.forall {l =>
        l.size == n && l.forall(List(1, 2, 3). contains)}}

  property("Q6.2 the elements of a sample are independet") =
    multUni(2, 1, 2, 3).sample(1000).chain.toSet.size === 9

  // Q7
  property("Q7 genEither gives both Left and Right") =
    val sample = Gen.listOfN(200, Gens.genEither[Int, String])
    forAll(sample) {l => l.exists(_.isLeft) && l.exists(_.isRight)}

  // Q8-9
  def checkParser (parse: (Int, Int, String) => Option[Option[Int]]) =
    forAll {(low: Int, high: Int, n: Int) =>
      val expected = if low <= n && n <= high then Some(n) else None
      parse(low, high, n.toString) === Some(expected)}
    && forAll {(n: Int) =>
      parse(n, n, n.toString) === Some(Some(n))}
    && parse(0, 9, "abc") === Some(None)
    && parse(0, 9, "") === Some(None)
    && parse(0, 9, "99999999999") === Some(None)
  
  property("Q8 intBetween") =
    import Sliceable.*
    checkParser {(l, h, s) => IntervalParser1.intBetween(l, h).run(s).toOption}
  
  property("Q9 intBetween for any parser implementation") =
    import IntervalParser2.*
    def f [P[+_]] (p: Parsers[ParseError, P]) (l: Int, h: Int, s: String) =
      import p.run
      p.intBetween(l,h).run(s).toOption
    checkParser(f(Sliceable))

  
  // Q10-12: a tiny reservation system, so that the laws can be run. Payments of negative amounts and reservations without
  // a valid payment fail. If 'broken', then the system forgets what it is told: write Toy(true) below to see the laws
  // fail.

  given Member[List] with
    def contains[A] (fa: List[A], a: A): Boolean = fa.contains(a)

  class Toy (broken: Boolean) extends FullyAbstractTrains.ReservationSystem [String, Int, String, String, Boolean, Int,
    Int, List]:
      var paid: Set[Int] = Set()
      var pax: List[(Boolean, String)] = Nil
      def pay (creditCard: String, amount: Int) = 
        if amount < 0 then Left("negative")
        else 
          if !broken then paid = paid + amount
          Right(amount)
      def reserve (passenger: String, train: Boolean, paymentId: Int) =
        if paymentId < 0 then Left("not paid")
        else 
          if !broken then pax = (train, passenger) :: pax
          Right(pax.size)
      def validate (paymentId: Int) = paid.contains(paymentId)
      def paxOnTrain (train: Boolean) = pax.filter {_._1 == train}.map {_._2}

  
  property("Q12 law1 holds for a correct system") = Toy(false).law1
  property("Q12 law2 holds for a correct system") = Toy(false).law2
end ExamSpec

// vim:cc=66
