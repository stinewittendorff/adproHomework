// Advanced Programming, A. Wąsowski, IT University of Copenhagen
// Based on Monads for functional programming by Phil Wadler (Sections 1-2)

package adpro.eval

import org.scalacheck.{Arbitrary, Prop}
import org.scalacheck.Prop.*

// Equivalence is type checked stronger than Equality
// and its definition does not have issues with Matchable in Scala 3
import org.scalactic.TypeCheckedTripleEquals.*
import org.scalactic.Equivalence

// We first include implementation of Functor and Monad type classes for
// convenience (these are taken from the textbook repo, but should  be the same
// or very similar to ours from the monad week)
// You can scroll down until "end Monad"

trait Functor[F[_]]:
  extension [A](fa: F[A])
    def map[B](f: A => B): F[B]

  extension [A, B](fab: F[(A, B)])
    def distribute: (F[A], F[B]) =
      (fab.map(_(0)), fab.map(_(1)))

  extension [A, B](e: Either[F[A], F[B]])
    def codistribute: F[Either[A, B]] = e match
      case Left(fa) => fa.map(Left(_))
      case Right(fb) => fb.map(Right(_))

end Functor


trait Monad[F[_]] extends Functor[F]:
  def unit[A](a: => A): F[A]

  extension [A](fa: F[A])
    def flatMap[B](f: A => F[B]): F[B] =
      fa.map(f).join

    def map[B](f: A => B): F[B] =
      fa.flatMap(a => unit(f(a)))

    def map2[B, C](fb: F[B])(f: (A, B) => C): F[C] =
      fa.flatMap(a => fb.map(b => f(a, b)))

  def sequence[A](fas: List[F[A]]): F[List[A]] =
    fas.foldRight(unit(List[A]()))((fa, acc) => fa.map2(acc)(_ :: _))

  def traverse[A, B](as: List[A])(f: A => F[B]): F[List[B]] =
    as.foldRight(unit(List[B]()))((a, acc) => f(a).map2(acc)(_ :: _))

  extension [A](ffa: F[F[A]]) def join: F[A] =
    ffa.flatMap(identity)

  object laws:

    /* The triple equality below (===) uses the Equality instance to check
     * equality (by default the same as == but we can override it). */

    def associative[A, B, C](using Arbitrary[F[A]], Arbitrary[A => F[B]],
      Arbitrary[B => F[C]], Equivalence[F[C]]): Prop =
      forAll { (x: F[A], f: A => F[B], g: B => F[C]) =>
        val left = x.flatMap[B](f).flatMap[C](g)
        val right = x.flatMap[C] { a => f(a).flatMap[C](g) }
        (left === right) :| s"left:$left right:$right"
      }

    def identityRight[A](using Arbitrary[F[A]], Arbitrary[A => F[A]], Equivalence[F[A]]) =
      forAll { (x: F[A], f: A => F[A]) =>
        val result = x.flatMap[A](unit[A])
        (result === x) :| s"got:$result expected:$x" }

    def identityLeft[A: Arbitrary](using Arbitrary[A => F[A]], Equivalence[F[A]]) =
      forAll { (y: A, f: A => F[A]) =>
        val left = unit[A](y).flatMap[A](f)
        val right = f(y)
        (left === right) :| s"left:$left right:$right" }

    def identity[A: Arbitrary](using Arbitrary[F[A]], Arbitrary[A => F[A]],
      Equivalence[F[A]]): Prop =
      { "identity left: " |: identityLeft[A]  } &&
      { "identity right:" |: identityRight[A] }

    def monad[A: Arbitrary, B, C] (using Arbitrary[F[A]], Arbitrary[A => F[A]],
      Arbitrary[A => F[B]], Arbitrary[B => F[C]]): Prop =
      { "associative:" |: this.associative[A,B,C] } &&
      { "identity:   " |: this.identity[A] }

  end laws

end Monad

// Section 2.1 [Wadler]
// This is Wadler's Term language in Scala:

enum Term:
  case Cons(value: Int)
  case Div(left: Term, right: Term)

import Term.*

object BasicEvaluator:
  def eval(term: Term): Int = term match
    case Cons(a) => a
    case Div(t,u) => eval(t) / eval(u)

// Section 2.2: Exceptions

object ExceptionEvaluator:

  // Exercise 1

  type Exception = String
  enum M[+A]:
    case Raise (e: Exception) extends M[Nothing]
    case Return (a: A)

  import M.*

  def eval(term: Term): M[Int] = term match
    // A constant can never fail, so just wrap the value
    case Cons(a) => Return(a)
    // No monad yet: after each recursive call we must check by hand
    // whether it failed, and if so pass the same error on
    case Div(t, u) => eval(t) match
      case Raise(e) => Raise(e)
      case Return(a) => eval(u) match
        case Raise(e) => Raise(e)
        case Return(b) =>
          //both sides succeeds. This is the only place where a new error can appear
          if b == 0 then 
            Raise("divide by zero")
          else 
            Return (a / b)
      

  // Exercise 2
  // M is like Either[String, A]: Raise is Left and Return is Right.
  // We only define unit and flatMap. The trait derives map from them. 
  given mIsMonad: Monad[M] = new:

    // The simplest successful computation
    def unit[A](a: => A): M[A] = Return(a)

    extension [A](ma: M[A])
      // the error check from exercise 1, now written only once
      override def flatMap[B](f: A => M[B]): M[B] = ma match
        case Raise(e) => Raise(e)    //failed: skip f, keep the error
        case Return(a) => f(a)       //succeeded: continue with a

    
  // Exercise 3
  def evalMonad(term: Term): M[Int] = 
    term match
      case Cons(a) => mIsMonad.unit(a)
      // a and b are plain Ints here. flatMap has already unpacked them, and it stops the computation if one of the
      // sides failed
      case Div(t, u) =>
        evalMonad(t).flatMap {a => 
          evalMonad(u).flatMap{b => 
            if b == 0 then 
              Raise("divide by zero")
            else 
              mIsMonad.unit(a / b)
          }
        }
    


  // Exercise 4
  def evalForYield(term: Term): M[Int] = 
    term match
      case Cons(a) => mIsMonad.unit(a)
      // The compiler translates each <- to flatMap (the last one to map).
      // the zero check gets its own line, because "if" as a guard in the for would need withFilter, 
      // which M does not have
      case Div(t, u) => 
        for 
          a <- evalForYield(t)
          b <- evalForYield(u)
          r <- if b == 0 
               then Raise("divide by zero")
               else mIsMonad.unit(a / b)
        yield r    

end ExceptionEvaluator


// Section 2.3: State

object StateEvaluator:

  type State = Int
  case class M[+A] (step: State => (A,State))

  // This is a week equivalence test that we need because
  // we cannot compare functions in a programming language
  given equiv: [A] => Equivalence[M[A]] = new:
    def areEquivalent(a1: M[A], a2: M[A]): Boolean =
      (-500 to 500).forall { n => a1.step(n) == a2.step(n) }


  // Exercise 5
  // the state is a counter of divisions. An M[Int] is a function that takes the current counter
  // and returns a value and a new counter
  def eval (term: Term): M[Int] = 
    term match
      // No division here, so the counter x is returned unchanged
      case Cons(a) => M {x => (a, x)}
      // Thread the counter by hand: x goes into t, y comes out of t and goes into u, z comes out of u.
      // Add 1 for this division.
      case Div(t, u) => M { x => 
        val (a, y) = eval(t).step(x)
        val (b, z) = eval(u).step(y)
        (a / b, z + 1)
      }
    

  // Exercise 6
  // The same idea as adpro.State
  given mIsMonad: Monad[M] = new:

    // Return a and leave the state alone
    def unit[A](a: => A): M[A] = M{x => (a, x)}

    extension [A](ma: M[A])
      // run ma from state x, use its value a to choose the next computation, and run that one from the 
      // new state y. We do not count here, as then we would count every flatMap and not only the 
      // divisions (this would also break the monad laws)
      override def flatMap[B](f: A => M[B]): M[B] = 
        M { x => 
          val (a, y) = ma.step(x)
          f(a).step(y)
          }

  // Exercise 7
  def tick: M[Unit] = M { (x: State) => ((), x+1) }

  // tick has no interesting value (Unit), it only adds 1 to the counter
  def evalMonad (term: Term): M[Int] = 
    term match
      case Cons(a) => mIsMonad.unit(a)
      // The states x, y, z from exercise 5 are gone: flatMap passes them
      case Div(t, u) => 
        evalMonad(t).flatMap { a => 
          evalMonad(u).flatMap { b =>
            tick.flatMap {_ => mIsMonad.unit(a / b)}
          }
        }
    

  // Exercise 8
  def evalForYield (term: Term): M[Int] = 
    term match
      case Cons(a) => mIsMonad.unit(a)
      case Div(t, u) => 
        for 
          a <- evalForYield(t)
          b <- evalForYield(u)
          _ <- tick              //only the effect matters, ignore the ()
        yield a / b
    

end StateEvaluator

// Section 2.4 [Wadler] Variation three: Output

object OutputEvaluator:

  // We now define the state of an evaluator that outputs the results of
  // reductions
  type Output = String
  case class M[+A] (o: Output, a: A)

  // A helper function from the paper
  def line (a: Term) (v: Int): Output =
    "eval(" + a.toString + ") <= " + v.toString + "\n"

  // Exercise 9
  def eval (term: Term): M[Int] = 
    term match
      // Every term logs one line about about its own result
      case Cons(a) => M(line(term)(a), a)
      // Join the logs by hand, in evaluation order: first the log of t,
      // then the log of u, and last the line for this division
      case Div(t, u) => 
        val M(x, a) = eval(t)
        val M(y, b) = eval(u)
        M(x + y + line(term)(a / b), a / b)
    

  // Exercise 10
  given mIsMonad: Monad[M] = new:

    //No output. The empty string is needed for the identity laws as, "" + s == s and s + "" == s
    def unit[A](a: => A): M[A] = M("", a)

    extension [A](ma: M[A])
      // Continue with the value a, and put the old output before the new. Associativity holds because string + is 
      // associative 
      override def flatMap[B](f: A => M[B]): M[B] =
        val M(x, a) = ma
        val M(y, b) = f(a)
        M(x + y, b)
        

  // Exercise 11
  def out (o: Output): M[Unit] = M (o, ())

  // out has no interesting value (Unit), it only writes the output
  def evalMonad (term: Term): M[Int] = 
    term match
      // Constants are logged too, so unit alone is not enough here
      case Cons(a) => out(line(term)(a)).flatMap {_ => mIsMonad.unit(a)}
      //out comes last, so that the lines of t and u are printed first
      case Div(t, u) => 
        evalMonad(t).flatMap {a =>
          evalMonad(u).flatMap {b => 
            out(line(term)(a / b)).flatMap {_ => mIsMonad.unit(a / b)}
          }
        }
    

  // Exercise 12
  def evalForYield (term: Term): M[Int] = 
    term match
      case Cons(a) => 
        for _ <- out(line(term)(a))
        yield a
      case Div(t, u) =>
        for
          a <- evalForYield(t)
          b <- evalForYield(u)
          _ <- out(line(term)(a / b))
        yield a / b
    

  // Exercise 13
  // The monadic evaluators above already have the shape from the paper: evaluate t, evaluate u, do the effect, 
  // return a / b. Compare the Div case of evalForYield in the three objects. The lines for a and b are the same, and 
  // only the line with the effect differs:
  //
  //   exceptions:  r <- if b == 0 then Raise(..) else unit(a / b)
  //   state:       _ <- tick
  //   output:      _ <- out(line(term)(a / b))
  //
  //  So yes, we get to the same point as Wadler. Changing the effect
  //  means changing M, its unit and flatMap, and one line in the Div
  //  case (output also changes Cons, since constants are logged).
  //  In Exercises 1, 5 and 9 the effect was mixed into the recursion, so
  //  each new effect meant rewriting the entire evaluator.
  //
  //  It was valuable, because it shows what a monad is good for: the
  //  plumbing (checking errors, passing state, joining output) is
  //  written once in flatMap, and the types still show which effect is
  //  used. The price is that the reader has to know flatMap, and that
  //  combining two effects would need a new monad.

// vim:cc=72:tw=72
