/* This file is empty on purpose.   It is added, and configured if you
 * wanted to add your own tests during the exam.  It is not graded and
 * should not be submitted.
 */


// HOW TO READ THIS FILE
//
// Every object below tests one part of the exam:
//    ExceptionalOptionsSpec   Q1 and Q2
//    PrimesSpec               Q3
//    ApplesSpec               Q6 and Q7
//    SizedListsSpec           Q8, Q9, Q10 and Q11
//
// Q5 is a test itself. It is the class primesApartTest in Exam.scala, and
// scala-cli finds it and runs it together with these.
//
// Q4 and the written parts of Q6, Q10 and Q11 are in English, so they cannot
// be tested.
//
// A test always has the same shape:
//
//    property("a name") = something that is true, if the code is right
//
// There are two kinds, and you find both in this file:
//    scenario test   one fixed example, no forAll
//    property test   forAll { (x: SomeType) => ... }, which runs 100 times
//                    with random values
//
//    result ?= expected    is like ==, but if the test fails, it also prints
//                          "Expected ... but got ..."
//
// This file only compiles when all the questions have an answer. If you have
// not come that far, put /* and */ around the objects you cannot use yet.
//
// Run with:   scala-cli test .

package adpro

import org.scalacheck.{Gen, Arbitrary, Prop}
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Prop.{forAll, forAllNoShrink}
import org.scalacheck.Prop.*

object Exam2022AutumnSpec
  extends org.scalacheck.Properties("exam-2022"):

  // Q1

  property("A test that always passes (a sanity check)") = 
    forAll { (n: Int) => n == n }

end Exam2022AutumnSpec

// typeChecks("some code") is true if the code compiles, and false if it does
// not. We need it for SizedList, where the whole point is that wrong code
// must NOT compile. It is only used in this file, you do not need it in the
// exam.
import scala.compiletime.testing.typeChecks

// ##### QUESTIONS 1 AND 2: SafeTotal and headOption ######################
object ExceptionalOptionsSpec
  extends org.scalacheck.Properties("options__"):

  import ExceptionalOptions.*

  // Division is a good example of an impure function, because it throws an
  // ArithmeticException when we divide by 0. So this must be None.
  property("Q1 SafeTotal gives None on an exception") =
    SafeTotal((n: Int) => 10 / n)(0) ?= None

  // ??? throws a NotImplementedError. That is a Throwable, but not an
  // Exception. This test fails if you only catch Exception.
  property("Q1 SafeTotal also catches Throwables that are not Exceptions") =
    SafeTotal((n: Int) => (??? : Int))(0) ?= None

  // The other half of the question: when nothing goes wrong, we get the same
  // value as from f, inside a Some. n + 1 never throws.
  property("Q1 SafeTotal gives Some of the value otherwise") =
    forAll { (n: Int) => SafeTotal((x: Int) => x + 1)(n) ?= Some(n + 1) }

  // The edge case. This is where the normal `head` crashes.
  property("Q2 headOption of an empty list") =
    headOption(List[Int]()) ?= None

  // A useful trick: the standard library already has a headOption, so we can
  // compare with it on random lists. Whenever a function that you KNOW is
  // right exists, use it as the expected value.
  property("Q2 headOption is the same as in the standard library") =
    forAll { (l: List[Int]) => headOption(l) ?= l.headOption }

end ExceptionalOptionsSpec



// ##### QUESTION 3: primesApart #########################################
// The lists are infinite, so we can never compare the whole list. The recipe
// is always:   take(n), then toList, then compare.
object PrimesSpec
  extends org.scalacheck.Properties("primes___"):

  import PrimesAndLaziness.*

  // The example from the exam text. Always use it as your first test.
  property("Q3 the example with n = 2") =
    primesApart(2).take(4).toList ?= List((3,5), (5,7), (11,13), (17,19))

  // These numbers can be checked in a table of primes: there are no primes
  // between 139 and 149, and none between 181 and 191.
  property("Q3 p1 and p2") = (p1, p2) ?= (139, 149)
  property("Q3 p3 and p4") = (p3, p4) ?= (181, 191)

  // "Consecutive" is easy to forget. (3, 13) is also 10 apart, but it must
  // not be in the list. So for the first 5 pairs, we check that no number
  // strictly between a and b is a prime.
  //
  // `to` includes the last number and `until` does not, so
  // (a + 1) until b  is all the numbers between them.
  def isPrime(n: Int): Boolean = n > 1 && (2 until n).forall { n % _ != 0 }

  property("Q3 the primes in a pair are consecutive") =
    forAllNoShrink(Gen.choose(1, 10).map(_ * 2)) { n =>
      primesApart(n).take(5).toList.forall { (a, b) =>
        isPrime(a) && isPrime(b) && ((a + 1) until b).forall { !isPrime(_) }
      }
    }

end PrimesSpec



// ##### QUESTIONS 6 AND 7: Better #######################################
object ApplesSpec
  extends org.scalacheck.Properties("apples___"):

  // The word `given` must be in the import. A * takes all the normal names,
  // but not the givens, and then the compiler cannot find Better[Apple].
  import ApplesToApples.{given, *}

  // The two assertions from the exam text.
  property("Q6 pickBetter picks the big apple") =
    pickBetter(bigApple, smallApple) ?= bigApple

  property("Q7 the big apple is better") = bigApple betterThan smallApple

  // The big apple must also win when it is on the RIGHT side. Without this
  // test, a leftBetter that always says true would pass.
  property("Q6 the order does not matter") =
    pickBetter(smallApple, bigApple) ?= bigApple

  // Property tests with random weights. ScalaCheck does not know how to make
  // a random Apple, but it can make an Int. So we ask for two Ints and make
  // the apples ourselves. That is easier than writing an Arbitrary[Apple].
  property("Q6 pickBetter always picks the largest weight") =
    forAll { (v: Int, w: Int) =>
      pickBetter(Apple(v), Apple(w)).weight ?= v.max(w)
    }

  property("Q7 betterThan is the same as a larger weight") =
    forAll { (v: Int, w: Int) =>
      (Apple(v) betterThan Apple(w)) ?= (v > w)
    }

  // Q7 says "for any type T". So we make an instance for another type, here
  // "a longer String is better", and check that betterThan works for it. If
  // you wrote the easier version for apples only, this does not compile.
  given Better[String] with
    def leftBetter(left: String, right: String): Boolean =
      left.length > right.length

  property("Q7 betterThan works for other types than Apple") =
    "banana" betterThan "kiwi"

end ApplesSpec



// ##### QUESTIONS 8, 9, 10 AND 11: SizedList ############################
object SizedListsSpec
  extends org.scalacheck.Properties("sized____"):

  import SizedLists.*
  import SizedLists.SizedList.*

  // The type is written here on purpose. If your l1 or l2 has another type,
  // this file does not compile. The compiler is the test.
  property("Q8 l1") =
    val l: SizedList[Int, Inc[Null]] = l1
    l ?= Cons(41, Empty)

  property("Q8 l2") =
    val l: SizedList[Int, Inc[Inc[Inc[Null]]]] = l2
    l ?= Cons(3, Cons(1, Cons(4, Empty)))

  // A random list with exactly three elements. As with the apples, we take
  // three random Ints and build the list ourselves.
  property("Q9 third of a list with 3 elements") =
    forAll { (a: Int, b: Int, c: Int) =>
      third(Cons(a, Cons(b, Cons(c, Empty)))) ?= c
    }

  // "AT LEAST three", so four must work too. This fails to compile if you
  // wrote Null instead of S in the signature.
  property("Q9 third of a list with 4 elements") =
    third(Cons(1, Cons(2, Cons(3, Cons(4, Empty))))) ?= 3

  // And a list with two elements must be refused by the compiler. The first
  // line is a check of the test itself: the same code with three elements
  // DOES compile, so the second one is not refused because of a typing error.
  property("Q9 third does not compile for a list with 2 elements") =
    typeChecks("third(Cons(1, Cons(2, Cons(3, Empty))))")
    && !typeChecks("third(Cons(1, Cons(2, Empty)))")

  // Append to an empty list and to a longer one. The written types check
  // that the size grows by exactly one Inc.
  property("Q10 append to an empty list") =
    val l: SizedList[Int, Inc[Null]] = append(7, l0)
    l ?= Cons(7, Empty)

  property("Q10 append adds the element at the END") =
    val l: SizedList[Int, Inc[Inc[Inc[Inc[Null]]]]] = append(5, l2)
    l ?= Cons(3, Cons(1, Cons(4, Cons(5, Empty))))

  // The three examples from Q11. X <:< Y means "X is a subtype of Y", and
  // summon only compiles if it is true.
  property("Q11 the correct refinement") =
    typeChecks("""summon[SizedList[Int, Inc[Null]]
                     <:< SizedList[AnyVal, Inc[Null]]]""")

  property("Q11 the incorrect refinement in A") =
    !typeChecks("""summon[SizedList[AnyVal, Inc[Null]]
                      <:< SizedList[Int, Inc[Null]]]""")

  // The first line shows that Null really is a subtype of Any. So the only
  // reason that the second line does not compile is that S is invariant.
  property("Q11 the incorrect refinement in S") =
    typeChecks("summon[Null <:< Any]")
    && !typeChecks("summon[SizedList[Int, Null] <:< SizedList[Int, Any]]")

end SizedListsSpec
