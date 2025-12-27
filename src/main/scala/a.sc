sealed trait Sum[+E, +V] {
  def flatMap[E1 >: E, V1](f: V => Sum[E1, V1]): Sum[E1, V1] =
    this match {
      case Failure(e) => Failure(e)
      case Success(v) => f(v)
    }
}
final case class Failure[E](error: E) extends Sum[E, Nothing]
final case class Success[V](value: V) extends Sum[Nothing, V]

val s: Sum[Exception, Int] = Success(1);
val f: Int => Sum[Exception, String] = (i : Int) => Success(i.toString)

s.flatMap(f)


sealed trait Sum2[+E, +V] {
    def flatMap[EE >: E, V1](f: V => Sum2[EE, V1]): Sum2[EE, V1] = {
      this match {
        case Failure2(e) => Failure2(e)
        case Success2(v) => f(v)
      }
    }
}

final case class Failure2[E](value: E) extends Sum2[E, Nothing]
final case class Success2[V](value: V) extends Sum2[Nothing, V]



