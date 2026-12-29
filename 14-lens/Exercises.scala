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
    forAll {(c: C) => l.replace(l.get(c))(c) === c }

  // If we put twice, then only the last put counts
  def putPut[C: {Arbitrary, Equality}, A: Arbitrary](l: Lens[C, A]): Prop =
    forAll {(c: C, a1: A, a2: A) => l.replace(a2)(l.replace(a1)(c)) === l.replace(a2)(c) }

  def wellBehavedTotalLense[A: Arbitrary, C: Arbitrary](l: Lens[C, A]): Prop =
    (putGet(l) :| "PutGet law: ") && (getPut(l) :| "GetPut law: ")

  def veryWellBehavedTotalLense[A: Arbitrary, C: Arbitrary] (l: Lens[C,A]) =
    (wellBehavedTotalLense(l) :| "Well-behaved total lense")
      && (putPut(l) :| "PutPut law")



/* Exercise 3 
   Every lens here breaks exactly one law. For that law we want a test that passes when the law FAILS.
   
   We cannot just write != inside the forAll. That would claim that the law fails for every input, but it only
   fails for some. For example, L1 satisfies getPut on ("x", 0), because the number is already 0.

*/

object Ex03Spec
  extends org.scalacheck.Properties("ex03.."):

  property("Ex03.00: putGet && putPut for L1") =
    Laws.putGet(L1) && Laws.putPut(L1)
    
    // replace resets the number, so ("x", 7) becomes ("x", 0)
  property("Ex03.001: L1 fails with getPut") =
    forAll {(c: (String, Int)) =>
      c._2 != 0 ==> (L1.replace(L1.get(c))(c) != c) }

  property("Ex03.01: getPut && putPut laws") =
    Laws.getPut(L2) && Laws.putPut(L2)

  // The number is lost: we put ("x", 7) but we get ("x", 0)
  property("Ex03.011: L2 fails putGet") =
    forAll {(c: String, a: (String, Int)) => 
      a._2 != 0 ==> (L2.get(L2.replace(a)(c)) != a) }


  // Well behaved means putGet and getPut
  property("Ex03.02: L3 is well behaved") =
    Laws.wellBehavedTotalLense(L3)
  
  // two different puts increase the number more than a single put does
  property("Ex03.021: L3 fails putPut") =
    forAll { (c: (String, Int), a1: String, a2: String) =>
      (a1 != c._1 && a1 != a2) ==> (L3.replace(a2)(L3.replace(a1)(c)) != L3.replace(a2)(c)) }

end Ex03Spec



/* Exercise 4 
  Both sides hold on A, so get can always return one. replace has to remember the side: if it always answered
  Left, then GetPut would fail for every Right value.
*/

def codiag[A]: Lens[Either[A, A], A] =
  Lens[Either[A,A], A](get = _.merge)(replace = a => { 
    case Left(_) => Left(a)
    case Right(_) => Right(a)
  })


/* Exercise 5 
   Morris writes this as id ||| id (Listing 23). choice takes one lens for Left and one for Right. Both sides 
   are already an A, so both lenses are identity.*/

def codiag1[A]: Lens[Either[A, A], A] =
  lensChoice.choice(Iso.id[A], Iso.id[A])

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


// Without lenses: one copy for each level that we go through, and we have to repeat the path (itu.students, then "Alex")
// both to read and to write.
lazy val itu1: University = 
  itu.copy(students = 
    itu.students.updated("Alex", itu.students("Alex").copy(zipcode = "9100")))

/* Exercise 7 
   
   A lens for a field always has the same shape: get reads the field, and replace copies the object with a new value 
   in that field.
*/

lazy val _zipcode: Lens[Address, ZipCode] =
  Lens[Address, ZipCode](_.zipcode)(z => _.copy(zipcode = z))

lazy val _students: Lens[University, Students] =
  Lens[University, Students](_.students)(s => _.copy(students = s))

// University -> Students -> (maybe) Alex's Address -> ZipCode
// The middle step is an Optional, because "Alex" might not be in the map.
// (The sheet mentions composeOptional; in Monocle 3 it is replaced by andThen.)
lazy val itu2: University =
  _students
    .andThen(index[Students, Name, Address]("Alex"))
    .andThen(_zipcode)
    .replace("9100")(itu)



/* Exercise 8 */

val _zipcode1 : Lens[Address, ZipCode] =
  Focus[Address](_.zipcode)

// Focus generates the same get and replace as we wrote by hand in Exercise 7
lazy val _students1: Lens[University, Students] =
  Focus[University](_.students)

lazy val itu3: University =
  _students1
    .andThen(index[Students, Name, Address]("Alex"))
    .andThen(_zipcode1)
    .replace("9100")(itu)

lazy val itu4: University =
  itu
    .focus(_.students)
    .at("Alex")
    .some
    .andThen(_zipcode) // focus syntax is not implemented for Optionals in monocle
    .replace("9100")

/* Exercise 9 

   each is a Traversel: it focuses on all the values in the map at once. We use modify and not replace, because
   the new country depends on the old.
*/

lazy val _country: Lens[Address,String] = Focus[Address](_.country)

lazy val itu5: University =
  _students
    .andThen(each[Students, Address])
    .andThen(_country)
    .modify(_.toUpperCase)(itu)



/* Exercise 10 

   As in Exercise 9, but filterIndex only focuses on the entries whose key (the student name) satisfies the predicate.
   The rest of the map is unchanged.
*/

lazy val itu6: University =
  _students
    .andThen(filterIndex[Students, Name, Address](_.startsWith("A")))
    .andThen(_country)
    .modify(_.toUpperCase)(itu)


/* Exercise 11 */

// Partial version: if there is n n-th element, then get gives None and replace returns the list unchanged. Counting
// starts at 0.
def ith[A](n: Integer): Optional[List[A], A] =
  Optional[List[A], A]
    (l => l.lift(n))      // lift turns l(n) into an Option instead of an exception
    (a => l => if l.isDefinedAt(n) then l.updated(n, a) else l)

// Total version, for n >= 0: get falls back to the default, and replace first fills the list up with defaults until
// position n exists. Note that GetPut fails if the list is too short: putting back the default that we got makes the
// list longer. PutGet and PutPut hold.
def ith1[A](default: A)(n: Integer): Lens[List[A], A] =
  Lens[List[A], A]
    (l => l.applyOrElse(n, _ => default))
    (a => l => l.padTo(n + 1, default).updated(n, a))


/* Exercise 12

   The third element has index 2. Compare with list0[2]++ in Java
*/

val list0: List[Int] = List(1, 2, 3, 4, 5, 6)

lazy val list1: List[Int] = ith[Int](2).modify(_ + 1)(list0)
