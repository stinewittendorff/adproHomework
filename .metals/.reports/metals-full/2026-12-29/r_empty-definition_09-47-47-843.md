error id: file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/14-lens/Exercises.scala:
file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/14-lens/Exercises.scala
empty definition using pc, found symbol in pc: 
empty definition using semanticdb

found definition using fallback; symbol Arbitrary
offset: 2167
uri: file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/14-lens/Exercises.scala
text:
```scala
/* Advanced Programming, A. Wąsowski, IT University of Copenhagen */

package adpro.lens

import monocle.*
import monocle.syntax.all.*
import monocle.function.all.*
import monocle.PLens.lensChoice

import org.scalacheck.{Arbitrary, Prop}
import org.scalacheck.Prop.*

import org.scalactic.Equality
import org.scalactic.TripleEquals.*

// Used by 'each' in monocle
import cats.Order
import cats.implicits.catsKernelStdOrderForString



/* Exercise 1 */
// A lens from C (the big, concrete value) to A (the small part we look at) is built from two functions
// get: C => A             take the part out
// replace: A => C => C    put a new part in, and return a new whole
// Monocle calls "put" replace, and replace is curried 

// Foster p.6 , first example. replace always resets the number to 0
val L1 = Lens[(String,Int), String](get = _._1)(replace = s1 => _ => (s1, 0))

// Foster p.6, second example. The view is bigger than the source: get invents a 0, and replace has nowhere to store 
// the number, so it throws it away.
lazy val L2: Lens[String, (String, Int)] =
  Lens[String, (String, Int)](get = s => (s,0))(replace = (s1, _) => _ => s1)

// Foster p.7. The number counts how many times the string was changed: it is kept if we put back the same string,
// and increased by 1 otherwise.
lazy val L3: Lens[(String,Int), String] =
  Lens[(String, Int), String](get = _._1)(replace = s1 => (s,n) => if s1 == s then (s,n) else (s1, n +1 ))

/* Exercise 2
  Each law is one equation that must hold for all inputs, so each becomes a forAll over the variables in the
  equation.

  The context bounds tell what each law needs: Arbitrary for the types we generate, and Equality for the type of the 
  two sides we compare with ===
 */

object Laws:

  // If we put a in, then we get the same a out
  def putGet[C: Arbitrary, A: {Arbitrary, Equality}](l: Lens[C, A]): Prop =
    forAll {(c: C, a: A) => l.get(l.replace(a)(c)) === a }

  // If we put back exactly what we got, then nothing changes
  def getPut[C: {Arbitrary, Equality}, A](l: Lens[C, A]): Prop =
    forAll {(c: C) => l.replace(l.get(c)(c)) === c }

  def putPut[C: {Arbitrary, Equality}, A: Arbit@@rary](l: Lens[C, A]): Prop =
    ???

  def wellBehavedTotalLense[A: Arbitrary, C: Arbitrary](l: Lens[C, A]): Prop =
    (putGet(l) :| "PutGet law: ") && (getPut(l) :| "GetPut law: ")

  def veryWellBehavedTotalLense[A: Arbitrary, C: Arbitrary] (l: Lens[C,A]) =
    (wellBehavedTotalLense(l) :| "Well-behaved total lense")
      && (putPut(l) :| "PutPut law")



/* Exercise 3 */

object Ex03Spec
  extends org.scalacheck.Properties("ex03.."):

  property("Ex03.00: putGet && putPut for L1") =
    ???

  property("Ex03.01: getPut && putPut laws") =
    ???

  property("Ex03.02: L3 is well behaved") =
    ???

end Ex03Spec



/* Exercise 4 */

def codiag[A]: Lens[Either[A, A], A] =
  ???


/* Exercise 5 */

def codiag1[A]: Lens[Either[A, A], A] =
  ???


/* Exercise 6 */

type ZipCode = String
type Name = String
type Students = Map[Name, Address]

case class Address (
  val zipcode: ZipCode,
  val country: String
)

case class University (
  val students: Students,
  val address: Address
)

val itu = University(
  students = Map[Name, Address] (
    "Stefan"    -> Address ("2300",   "Denmark"),
    "Axel"      -> Address ("91000",  "France"),
    "Alex"      -> Address ("2800",   "Denmark"),
    "Christian" -> Address ("D-4242", "Germany"),
    "Andrzej"   -> Address ("00-950", "Poland"),
    "Thorsten"  -> Address ("6767",   "Sweden")
  ),
  address = Address("2300", "Amager")
)

lazy val itu1: University = ???

/* Exercise 7 */

lazy val _zipcode: Lens[Address, ZipCode] =
  ???

lazy val _students: Lens[University, Students] =
  ???

lazy val itu2: University =
  ???




/* Exercise 8 */

val _zipcode1 : Lens[Address, ZipCode] =
  Focus[Address](_.zipcode)

lazy val _students1: Lens[University, Students] =
  ???

lazy val itu3: University =
  ???

val itu4: University =
  itu
    .focus(_.students)
    .at("Alex")
    .some
    .andThen(_zipcode) // focus syntax is not implemented for Optionals in monocle
    .replace("9100")

/* Exercise 9 */

lazy val _country: Lens[Address,String] = ???

lazy val itu5: University =
  ???



/* Exercise 10 */

lazy val itu6: University =
  ???


/* Exercise 11 */

def ith[A](n: Integer): Optional[List[A], A] =
  ???

def ith1[A](default: A)(n: Integer): Lens[List[A], A] =
  ???


/* Exercise 12 */

val list0: List[Int] = List(1, 2, 3, 4, 5, 6)

lazy val list1: List[Int] = ???

```


#### Short summary: 

empty definition using pc, found symbol in pc: 