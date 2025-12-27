trait Monad[M[_]] {
  def flatMap[A, B](ma: M[A])(f: A => M[B]): M[B]
  def pure[A](a: A): M[A]

  def map[A, B](ma: M[A])(f: A => B): M[B] = {
    flatMap(ma)(a => pure(f(a)))
  }
}


trait Monad1[M[_]] {
  def flatMap[A, B](f: A => M[B]): M[B]
  def pure[A](a: A): M[A]

  def map[A, B](f: A => B): M[B] = {
    val f1: (A => M[B]) = { a => pure(f(a))}
    flatMap(f1)
  }
}

// State: encapsulates a computation with side effects on a state
case class State[S, R](run: S => (S, R))

// runState: actually run a function on the current state,
// returning the new (modified) state and a result
def runState[S, R]: State[S, R] => S => (S, R) = {
  case State(f) => s => f(s)
}

object MonadExample extends App {
  println("App starts.")

  // put: substitute the state, forgetting about previous one, produce trivial result (unit)
  def put[S](s1: S): State[S, Unit] = State(s => (s1, ()))

  // get: return state as a result, while keeping the internal state unmodified
  def get[S]: State[S, S] = State(s => (s, s))

  /* This works fine and is seen when writing for:

  implicit class StateOps[S, A](sa: State[S, A]){
    // implicit class StateOps[S, A](sa: State[S, A]) {
    def flatMap[B](f: A => State[S, B]): State[S, B] = State { (s: S) =>
      val (s1, a): (S, A) = runState(sa)(s)
      runState(f(a))(s1)
    }

    def pure[C](c: C): State[S, C] = State(s => (s, c))

    def map[B](f: A => B): State[S, B] = {
      sa.flatMap((a: A) => pure(f(a)))
    }
  }*/
  // attempts at defining typeclass instance with extends
  // implicit class StateOps[S, A](sa: State[S, A]) extends Monad[State[S,A]] {
  // error: Type argument State[S, A] does not have the same kind as its bound [_$1]

  type State1[S] = {
    type λ[X] = State[S, X]
  }#λ[_]

//  implicit class StateOps1[S](sa: State[S, ?]) extends Monad1[State[S, ?]] {
//  // implicit class StateOps[S, A](sa: State[S, A]) {
//
//    def flatMap[A, B](f: A => State[S, B]): State[S, B] = State { (s: S) =>
//      val (s1, a) = runState(sa)(s)
//      runState(f(a))(s1)
//    }
//    def pure[C](c: C): State[S, C] = State(s => (s, c))
//    def map[A, B](f: A => B): State[S, B] = {
//      flatMap((a: A) => pure(f(a)))
//    }
//  }

//  def example_for_comprehension(): Unit = {
//    val s1i: State[String, Int] = State(s => (s, 1))
//    val s2d: State[String, Double] = State(s => (s + "; made float", 2.0))
//
//    val state = for {
//      i <- s1i
//      d <- s2d
//      _ = println("inside for: after s <- s1")
//      _ = println(s"Result of s1f: ${i}; result of s2d: ${d}")
//      // _ <- put("a")
//      result <- get
//    } yield {
//      println(result)
//      result
//    }
//
//    state.run("initial")
//  }
//
//  example_for_comprehension()
}

