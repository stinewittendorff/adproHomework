error id: D4087B3D97B6CEA19C3C7720116F7817
file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/08-parsing/Exercises.scala
### java.lang.NullPointerException: Cannot invoke "dotty.tools.dotc.parsing.Scanners$Region.commasExpectedInEnclosing()" because the return value of "dotty.tools.dotc.parsing.Scanners$Indented.outer()" is null

occurred in the presentation compiler.



action parameters:
uri: file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/08-parsing/Exercises.scala
text:
```scala
// Advanced Programming, A. Wąsowski, IT University of Copenhagen
// Based on Functional Programming in Scala, 2nd Edition

package adpro.parsing

import scala.util.matching.Regex

import org.scalacheck.*
import org.scalacheck.Prop.*

// ************************************************************************
// PART I
//
// An abstract, representation-independent, design of an algebra of parsing
// combinators.  This code can be compiled (checked for type errors), but to
// test it a concrete implementation of Parser, and ParseError is needed.
// ************************************************************************

trait Parsers[ParseError, Parser[+_]]:
  self =>

  def string(s: String): Parser[String]
  def char(c: Char): Parser[Char] =
    string(c.toString).map { _.charAt(0) }

  /** A default `succeed` implementation in terms of `string` and `map`. We
    * leave `succeed` abstract, since `map` is defined below in terms of
    * `flatMap` and `succeed`, which would be a circular definition! But we
    * include the definition here in case implementations wish to use it (say
    * if they provide a custom implementation of `map`, breaking the cycle)
    */
  def defaultSucceed[A](a: A): Parser[A] =
    string("").map { _ => a }

  def succeed[A](a: A): Parser[A]

  def regex(r: Regex): Parser[String]

  extension [A](p: Parser[A])
    def run(input: String): Either[ParseError, A]
    infix def or(p2: => Parser[A]): Parser[A]
    def |(p2: => Parser[A]): Parser[A] = p.or (p2)
    def slice: Parser[String]
    def flatMap[B](f: A => Parser[B]): Parser[B]
  end extension


  object Laws:

    // Storing the laws in the trait -- the will be instantiated when we have
    // concrete implementation.  Still without a concrete implementation they
    // can be type checked, when we compile.  This tells us that the
    // construction of the laws is type-correct (the first step for them
    // passing).

    val runChar = forAll { (c: Char) => char(c).run(c.toString) == Right(c) }

    val runString = forAll { (s: String) => string(s).run(s) == Right(s) }

    val abracadabra: Prop = Prop.protect {
      val p =  string("abra") | string("cadabra")
      { p.run("abra") == Right("abra") } :| "on abra"
        && { p.run("cadabra") == Right("cadabra") } :| "on cadabra" }

    val listOfOn: Prop = Prop.protect {
      val p = (string("ab") | string("cad")).listOfN(3)
      { p.run("ababcad") == Right(List("ab", "ab", "cad")) }      :| "#1"
        && { p.run("cadabab") == Right(List("cad", "ab", "ab")) } :| "#2"
        && { p.run("ababab")  == Right(List("ab", "ab", "ab")) }  :| "#3" }

    // map laws

    // Not planning to run this (would need equality on parsers),
    // but can write for type checking

    def mapStructurePreserving[A](p: Parser[A]): Boolean =
      p.map { a => a } == p

    // this test is possible to run once we implement things

    def mapStructurePreserving2succeed: Prop =
      forAll { (s: String, n: Int) =>
        val p = self.succeed(n)
        val p1 = self.map(p)(a => a)
        p.run(s) == p1.run(s)
      }

    // map2 laws

    def map2withTwoSuccesses: Prop =
      val p = self.succeed(42).map2(self.succeed(-42)) { _+_ }
      forAll { (input: String) => p.run(input) == Right(0) }

    // succeed laws

    def succeed = forAll { (a: Int, s: String) =>
        self.succeed(a).run(s) == Right(a) }

    // many laws

    def manyString =
      forAll { (s: String, n: Int) =>
        (s.size > 0 && !s.contains('x')) ==> {
          val k = (n % 100).abs
          val t = s.substring (0, Math.min (10, s.size))
          val p = string(t)
          val input = t * k + "xx" + t
          val output = List.fill(k)(t)
          val result = many(p).run(input)
          val expect =  Right(output)
          Prop(result == expect) :| s"got $result expected $expect"
      } }

    // many1 laws

    def many1Success = forAll { (s: String, n: Int) =>
      (s.size > 0 && !s.contains ('x')) ==> {
        val k = (n % 100).abs + 1
        val t = s.substring(0, Math.min(10, s.size))
        val input = t * k + "x" + t
        val output = List.fill(k)(t)
        string(t).many1.run(input) == Right(output)
      } }

    def many1Fail = forAll { (s: String, t: String) =>
      val q = t.substring(0, Math.min(10, t.size))
      !s.startsWith (q) ==> string(t).many1.run(s).isLeft
    }

    // listOfN laws

    def listOfN1 =
      (string("ab")|string("cad")).listOfN(3).run("ababcad")
        == Right(List("ab", "ab", "cad"))

    def listOfN2 =
      (string("ab")|string("cad")).listOfN(3).run("cadabab")
        == Right(List("cad", "ab", "ab"))

    def listOfN3 =
      (string("ab")|string("cad")).listOfN(3).run("ababab")
        == Right(List("ab", "ab", "ab"))

    def listOfN4 =
      (string("ab")|string("cad")).listOfN(2).run("cadabab")
        == Right(List("cad", "ab"))

    def listOfN5 =
      (string("ab")|string("cad")).listOfN(1).run("ababab")
        == Right(List("ab"))

    def listOfNFail =
       (string("ab")|string("cad")).listOfN(3).run("ababxcad").isLeft

    // or laws

    def orLeft =
      string("abra").or(string("cadabra")).run("abra ") == Right("abra")

    def orRight =
      string("abra").or(string("cadabra")).run("cadabra") == Right("cadabra")

    def orFail = string("abra").or(string("cadabra")).run("blablab").isLeft

    // string laws
    def stringEmpty =
      forAll { (s: String) => string("").run(s) == Right("") }

    def stringNegative =
      forAll { (s: String, t: String) =>
        !t.startsWith (s) ==> self.run (string (s)) (t).isLeft }

  end Laws

  // Exercise 1

  extension [A](p1: Parser[A])
    def map2[B, C](p2: => Parser[B]) (f: (A, B) => C): Parser[C] =
      p1.flatMap(a => p2.flatMap(b => succeed(f(a,b))))

    def product[B] (p2: => Parser[B]): Parser[(A,B)] =
      p1.flatMap(a => p2.flatMap(b => succeed(a,b)))

    // Write here:
    //
    // (1) The reason that both map2 and product do not declare the type parameter A, is because it is already bound by the extension
    // 'extension [A](p1: Parser[A])'. So when the method is called, A is therefore determined by the type of p1, which is the parser that the
    // method is called on. Only the new types B and C have to be declared on the method it self
    //
    // (2) It takes the second argument by-name because then p2 will only be evaluated if and when p1 is succeeded, and it has to be that
    // way so that recursive definitions such as 'many' can work. If p2 was evaluated straightaway then 'many' would call itself indefinitely
    // already in the building of the parser, before it has even parsed something, which would result in a stack overflow. 

    def **[B](p2: => Parser[B]): Parser[(A, B)] =
      p1.product(p2)
    def |*[B](p2: => Parser[B]): Parser[B] =
      p1.flatMap { s => p2 }
    def *| (p2: => Parser[Any]): Parser[A] =
      (p1 ** p2).map { (a, _) => a }
    def ? : Parser[Option[A]] =
      { p1.map { Some(_) } } | succeed(None)
    def * : Parser[List[A]] =
      p1.many
  end extension

  // Exercise 2

  extension [A](p: Parser[A])
    def many: Parser[List[A]] =
      {p.map2(p.many)((a, rest) => a :: rest) | succeed(Nil)}

  // Exercise 3

  extension [A](p: Parser[A])
    def map[B](f: A => B): Parser[B] =
      p.flatMap(a => succeed(f(a)))

  // Exercise 4

  // A better name would be: howManyA
  def manyA: Parser[Int] =
    char('a').many.map(_.size)

  // Exercise 5

  extension [A](p: Parser[A])
    def many1: Parser[List[A]] =
      p.map2(p.many)((a, rest) => a :: rest)

  // Because many1 runs on a parser, it makes sense to write it as a method on the parser, so that you can write p.many1 instead
  // of many1(p), exactly like p.many and p.map. This makes it easier to chain several combinators after each other, e.g. 
  // 'char('a').many1.map(_.size)' so that the code is read from left to right.

  // Exercise 6

  extension [A](p: Parser[A])
    def listOfN(n: Int): Parser[List[A]] =
      if n <= 0 then succeed(Nil)
      else p.map2(p.listOfN(n-1))((a,rest) => a :: rest)

  // Exercise 7

  def digitTimesA: Parser[Int] =
    regex("[0-9]".r).map(s => s.toInt).flatMap(n => char('a').listOfN(n).map(_ => n))
    

  // For Exercise 8 read the code below until you find it.

end Parsers

// **********************************************************************
// PART II
//
// A concrete implementation for our parsers, with optimized slicing and
// committing (the late variant in the chapter).  It provides all the
// basic operator implementations for Parsers and detailed representation
// of the parser data structures.
// **********************************************************************

case class ParseError(stack: List[(Location, String)] = Nil):

  def push(loc: Location, msg: String): ParseError =
    this.copy(stack = (loc, msg) :: stack)

  def label(s: String): ParseError =
    ParseError(latestLoc.map { (_, s) }.toList)

  def latest: Option[(Location,String)] =
    stack.lastOption

  def latestLoc: Option[Location] =
    latest.map { _._1 }

  /** Display collapsed error stack - any adjacent stack elements with the
    * same location are combined on one line. For the bottommost error, we
    * display the full line, with a caret pointing to the column of the error.
    * Example:
    * 1.1 file 'companies.json'; array
    * 5.1 object
    * 5.2 key-value
    * 5.10 ':'
    * { "MSFT" ; 24,
    *          ^
    */
  override def toString =
    if stack.isEmpty then "no error message"
    else
      val collapsed = collapseStack(stack)
      val context =
        collapsed.lastOption.map("\n\n" + _._1.currentLine).getOrElse("") +
        collapsed.lastOption.map("\n" + _._1.columnCaret).getOrElse("")
      collapsed.map((loc, msg) => s"${formatLoc(loc)} $msg").mkString("\n") + context

  /* Builds a collapsed version of the given error stack -
   * messages at the same location have their messages merged,
   * separated by semicolons */
  def collapseStack(s: List[(Location, String)]): List[(Location, String)] =
    s.groupBy(_._1).
      view.
      mapValues(_.map(_._2).mkString("; ")).
      toList.sortBy(_._1.offset)

  def formatLoc(l: Location): String = s"${l.line}.${l.col}"

end ParseError

case class Location(input: String, offset: Int = 0):

  /** The line number in the current input at the position offset */
  lazy val line: Int =
    input.slice(0, offset + 1).count { _ == '\n' } + 1

  /** The column number in the current input at the position offset */
  lazy val col: Int =
    input.slice(0, offset + 1).lastIndexOf('\n') match
      case -1 => offset + 1
      case lineStart => offset - lineStart

  /** Promote a location and a message to a ParseError */
  def toError(msg: String): ParseError =
    ParseError(List((this, msg)))

  /** Shift this location by n characters forward */
  def advanceBy(n: Int) = copy(offset = offset + n)

  /** The remaining input starting at this location */
  def remaining: String = input.substring(offset)

  /** A slice of the input starting at this location and having n chars */
  def slice(n: Int): String = input.substring(offset, offset + n)

  /* Returns the line corresponding to this location */
  def currentLine: String =
    if input.length > 1
    then
      val itr = input.linesIterator.drop(line - 1)
      if itr.hasNext then itr.next() else ""
    else ""

  def columnCaret = (" " * (col - 1)) + "^"

end Location

/** `isSliced` indicates if the current parser is surround by a `slice`
  * combinator. This lets us avoid building up values that will end up getting
  * thrown away. Mostly convenience functions used below. */
case class ParseState(loc: Location, isSliced: Boolean = false):
  def advanceBy(numChars: Int): ParseState =
    copy(loc = loc.advanceBy(numChars))
  def input: String = loc.input.substring(loc.offset)
  def unslice = copy(isSliced = false)
  def reslice(s: ParseState) = copy(isSliced = s.isSliced)
  def slice(n: Int) = loc.input.substring(loc.offset, loc.offset + n)
end ParseState

type Parser[+A] = ParseState => Result[A]

/** The result of a parse--a `Parser[A]` returns a `Result[A]`.
  *
  * There are three cases:
  *   - Success(a, n): a is the value, n is # of consumed characters
  *   - Slice(n): a successful slice; n is the # of consumed characters
  *   - Failure(n, isCommitted): a failing parse
  *
  * As usual, we define some helper functions on `Result`.
  *
  * `Result` is an example of a Generalized Algebraic Data Type (GADT),
  * which means that not all the data constructors of `Result` have
  * the same type. In particular, `Slice` _refines_ the `A` type
  * parameter to be `String`. If we pattern match on a `Result`
  * and obtain a `Slice`, we expect to be able to assume that `A` was
  * in fact `String` and use this type information elsewhere.
  */
enum Result[+A]:
  case Success(get: A, length: Int)
  case Failure(get: ParseError, isCommitted: Boolean) extends Result[Nothing]
  case Slice(length: Int) extends Result[String]

  /** A helper to extract the value from the result */
  def extract(input: String): Either[ParseError, A] = this match
    case Slice(length) => Right(input.substring(0, length))
    case Success(get, _) => Right(get)
    case Failure(get, _) => Left(get)

  /** Convert a parse result to a slice (failures remain failures). */
  def slice: Result[String] = this match
    case s @ Slice(_) => s
    case Success(_, length) => Slice(length)
    case f @ Failure(_, _) => f

  /* Used by `attempt`. */
  def uncommit: Result[A] = this match
    case Failure(e, true) => Failure(e, false)
    case _ => this

  /* Used by `flatMap` */
  def addCommit(isCommitted: Boolean): Result[A] = this match
    case Failure(e, c) => Failure(e, c || isCommitted)
    case _ => this

  /* Used by `scope`, `label`. */
  def mapError(f: ParseError => ParseError): Result[A] = this match
    case Failure(e, c) => Failure(f(e), c)
    case _ => this

  /** Adjust the number of characters consumed while producing the result. `n`
    * is the number of chars consumed by this particular parser that produced
    * the result (the total number of consumed. could be higher if other
    * parsers have already consumed some part of the input). */
  def advanceSuccess(n: Int): Result[A] = this match
    case Slice(length) => Slice(length + n)
    case Success(get, length) => Success(get, length + n)
    case Failure(_, _) => this

end Result

object Sliceable
  extends Parsers[ParseError, Parser]:

  import Result.{Slice, Success, Failure}

  // Exercise 8

  /** Consume no characters and succeed with the given value */
  def succeed[A](a: A): Parser[A] =
    (s: ParseState) => Success(a, 0)

  // For Exercise 9 continue reading below

  def string(w: String): Parser[String] = (s: ParseState) =>
    val i = firstNonmatchingIndex(s.loc.input, w, s.loc.offset)
    if i == -1 then // they matched
      if s.isSliced then Slice(w.length)
      else Success(w, w.length)
    else Failure(s.loc.advanceBy(i).toError(s"'$w'"), i != 0)

  /** Returns -1 if s.startsWith(s2), otherwise returns the
    * first index where the two strings differed. If s2 is
    * longer than s, returns s.length. Note: locally imperative. */
  def firstNonmatchingIndex(s: String, s2: String, offset: Int): Int =
    var i = 0
    while i + offset < s.length && i < s2.length do
      if s.charAt(i + offset) != s2.charAt(i) then return i
      i += 1
    if s.length - offset >= s2.length then -1
    else s.length - offset

  def fail(msg: String): Parser[Nothing] =
    (s: ParseState) => Failure(s.loc.toError(msg), true)


  extension [A](p: Parser[A])

    def run(s: String): Either[ParseError, A] =
      p(ParseState(Location(s), false)).extract(s)

    /* This implementation is rather delicate. Since we need an `A`
     * to generate the second parser, we need to run the first parser
     * 'unsliced', even if the `flatMap` is wrapped in a `slice` call.
     * Once we have the `A` and have generated the second parser to
     * run, we can 'reslice' the second parser.
     *
     * Note that this implementation is less efficient than it could
     * be in the case where the choice of the second parser does not
     * depend on the first (as in `map2`). In that case, we could
     * continue to run the first parser sliced.
     */
    def flatMap[B](f: A => Parser[B]): Parser[B] = (s: ParseState) =>
      p(s.unslice) match
      case Success(a, n) =>
        f(a)(s.advanceBy(n).reslice(s))
          .addCommit(n != 0)
          .advanceSuccess(n)
      case Slice(n) =>
        f(s.slice(n))(s.advanceBy(n).reslice(s)).advanceSuccess(n)
      case f @ Failure(_, _) => f

    def slice: Parser[String] =
      (s: ParseState) => p(s.copy(isSliced = true)).slice

  end extension

  // Exercise 9

  extension [A](p: Parser[A])
    def or(p2: => Parser[A]): Parser[A] =
      (s: ParseState) => 
        p(s) match
          case Failure(e, false) => p2(s)
          case endResult => endResult
      

  // Exercise 10

  def regex(r: Regex): Parser[String] = (s: ParseState) =>
    r.findPrefixOf(s.input) match
      case Some(m) => if s.isSliced then Slice(m.length) else  Success(m, m.length)
      case None => Failure(s.loc.toError(s"'$r'"), false)
  


end Sliceable

// *********************************************************************
// PART III
//
// An example implementation of JSON parser (it uses the abstract parser
// interface, but it is tested with the concrete implementation above)
// *********************************************************************

enum JSON:
  case JNull
  case JNumber(get: Double)
  case JString(get: String)
  case JBool(get: Boolean)
  case JArray(get: IndexedSeq[JSON])
  case JObject(get: Map[String, JSON])

class JSONParser[ParseError, Parser[+_]](P: Parsers[ParseError,Parser]):

  import P.*
  import JSON.*

  // Exercise 11

  lazy val QUOTED: Parser[String] =
    regex(""""([^"]*)"""".r).map(_.dropRight(1).substring(1))

  lazy val DOUBLE: Parser[Double] =
    regex("""(\+|-)?[0-9]+(\.[0-9]+((e|E)(-|\+)?[0-9]+)?)?""".r).map(_.toDouble)

  lazy val ws: Parser[Unit] =
    regex("""\s+""".r),

  // Exercise 13

  lazy val jnull: Parser[JSON] =
    ???

  lazy val jbool: Parser[JSON] =
    ???

  lazy val jstring: Parser[JString] =
    ???

  lazy val jnumber: Parser[JNumber] =
    ???

  // Exercise 13

  private lazy val commaSeparatedVals: Parser[List[JSON]] =
    ???

  lazy val jarray: Parser[JArray] =
    ???

  lazy val field: Parser[(String,JSON)] =
    ???

  private lazy val commaSeparatedFields: Parser[List[(String,JSON)]] =
    ???

  lazy val jobject: Parser[JObject] =
    ???

  lazy val json: Parser[JSON] =
    ???

  // Exercise 14 (no code)

  // Exercise 15
  //
  // Write here:
  //
  // (1) ...
  //
  // (2) ...

end JSONParser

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
	dotty.tools.dotc.parsing.Parsers$Parser.patDefOrDcl(Parsers.scala:4119)
	dotty.tools.dotc.parsing.Parsers$Parser.defOrDcl(Parsers.scala:4083)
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
	dotty.tools.dotc.parsing.Parsers$Parser.classDef(Parsers.scala:4358)
	dotty.tools.dotc.parsing.Parsers$Parser.tmplDef(Parsers.scala:4331)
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