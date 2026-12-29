error id: file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/10-prob/Exercises.scala:sample.
file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/10-prob/Exercises.scala
empty definition using pc, found symbol in pc: sample.
empty definition using semanticdb
empty definition using fallback
non-local guesses:
	 -probula/paulaWon/sample.
	 -probula/paulaWon/sample#
	 -probula/paulaWon/sample().
	 -Player.paulaWon.sample.
	 -Player.paulaWon.sample#
	 -Player.paulaWon.sample().
	 -Ball.paulaWon.sample.
	 -Ball.paulaWon.sample#
	 -Ball.paulaWon.sample().
	 -paulaWon/sample.
	 -paulaWon/sample#
	 -paulaWon/sample().
	 -scala/Predef.paulaWon.sample.
	 -scala/Predef.paulaWon.sample#
	 -scala/Predef.paulaWon.sample().
offset: 2399
uri: file://<HOME>/Desktop/Kandidat%20ITU/Advanced%20Programming/adproHomework/10-prob/Exercises.scala
text:
```scala
// Advanced Programming, Andrzej Wasowski
// Probabilistic Programming (AKA Probability is also a monad)
package adpro.prob

import probula.*

// Used by samplers
given rng: spire.random.rng.SecureJava
  = spire.random.rng.SecureJava.apply

val M = 42

val N = 20000.sampleSize

enum Player:
  case Peter, Paula

import Player.*

def next(player: Player): Player = player match
  case Peter => Paula
  case Paula => Peter

val BallsNo: Int = 8

// Exercise 1.

enum Ball:
  case Red, Black
import Ball.*


// n black balls and one red ball, so one succeeds out of n+1
def pick (n: Int): Dist[Ball] =
  probula.Bernoulli((1.0 / (n+1)).pr , Red, Black)

// Exercise 2.
//terminates because pick(0) always returns Red
def move(player: Player, n: Int): Dist[Player] =
  pick(n).flatMap{
    case Red => Dirac(player)
    case Black => move(next(player), n - 1)
  }

// Exercise 3.

// Probability that Paula wins given Paula starts (with BallsNo balls)
// BallsNo includes the red ball, so there are BallsNo - 1 black ones
def probPaulaStarts: Prob =
  move(Paula, BallsNo - 1).sample(N).pr(Paula)

// Probability that Paula wins given Peter starts (with BallsNo balls)
def probPeterStarts: Prob =
  move(Peter, BallsNo - 1).sample(N).pr(Paula)


// Exercise 4.

// no code, solve on paper

// Exercise 5.

//(who started, who won)
def gameResult: Dist[(Player, Player)] =
  Uniform(Peter, Paula).propDep{(starter: Player) => move(starter, BallsNo - 1)}

// probability that Paula won, not knowing who started; first the model
// conditioned that Paula wins
lazy val gameWonByPaula: Dist[(Player, Player)] =
  gameResult.matching {case (_, Paula) => }

// now the probability value
// (uses the unconditioned model)
lazy val paulaWinning: Prob =
  gameResult.sample(N).prMatching {case (_, Paula) => }

// probability that Paula started given she won
lazy val probPaulaStarted: Prob =
  gameWonByPaula.sample(N).prMatching {case (Paula, _) =>}

// Exercise 6.

val UpperBound = 6

// The distribution over the number of balls given that Paula has won
// (n is the total number of balls, so n-1 of them are black)
lazy val paulaWon: Dist[Int] =
  Uniform((1 to UpperBound)*)
    .propDep {(n: Int) => move(Paula, n - 1) }
    .matching{case (_, Paula) => }
    .map {(n, _) => n}

// The probability of the number of balls being odd, giventhat Paula has won
lazy val posteriorOdd: Prob =
  paulaWon.sampl@@e(N).pr((n: Int) => n % 2 == 1)

```


#### Short summary: 

empty definition using pc, found symbol in pc: sample.