import scala.annotation.tailrec
import scala.util.boundary.break

abstract class MyStream[+A] {
  def isEmpty: Boolean
  def head : A
  def tail : MyStream[A]

  def #::[B >: A](elem: B): MyStream[B] = OnePrependedStream(elem, this)
  def ++[B >: A](other: MyStream[B]) : MyStream[B] = ConcatStream(this, other)
  def map[B](f: A => B): MyStream[B] = MappedStream(this, f)

  def filter(f: A => Boolean): MyStream[A] = FilteredStream(this, f)

  @tailrec
  final def foreach[B >: A](f: B => Unit): Unit = {
     if (!isEmpty) {
       f(head)
       tail.foreach(f)
     }
  }
  def take(n: Int): MyStream[A] = {
    if(n <= 0) {
       EmptyStream
    } else {
       OnePrependedStream(head, tail.take(n-1))
    }
  }
  def takeAsList(n: Int): List[A] = {
    val result = scala.collection.mutable.ArrayBuffer.empty[A]

    var cur = this
    for (i <- 0 until n) {
      result += cur.head
      if (i < n - 1) {
        cur = cur.tail
      }
    }

    result.toList
  }

}

object EmptyStream extends MyStream[Nothing] {
  def isEmpty = true
  def head: Nothing = throw new RuntimeException("Head called on EmptyStream")
  def tail: MyStream[Nothing] = throw new RuntimeException("tail called on EmptyStream")
}


class OnePrependedStream[+A](elem: A, rest: MyStream[A]) extends MyStream[A] {
  def isEmpty = false
  def head: A = elem
  def tail: MyStream[A] = rest
}

class ConcatStream[+A](s1: MyStream[A], s2: MyStream[A]) extends MyStream[A] {
  def isEmpty: Boolean = s1.isEmpty && s2.isEmpty
  def head: A = if (!s1.isEmpty) { s1.head } else { s2.head }

  def tail: MyStream[A] = if (!s1.isEmpty) {
    ConcatStream(s1.tail, s2)
  } else {
    s2
  }
}

class GenStream[+A](elem: A, generator: A => A) extends MyStream[A] {
  def isEmpty = false
  val head: A = elem
  lazy val tail: MyStream[A] = {
     val tail_head: A = generator(elem)
     GenStream(tail_head, generator)
  }
}


class FilteredStream[A](source: MyStream[A], f: A => Boolean) extends MyStream[A] {
  final override def isEmpty: Boolean = {
    _head_tail
    false
  }

  lazy val _head_tail: Tuple2[A, FilteredStream[A]] = {
    var cur = source

    while (!f(cur.head)) {
      println(s"Entering while: cur.head=${cur.head}")
      cur = cur.tail
    }

    Tuple2(cur.head, FilteredStream(cur.tail, f))
  }
  def head: A = _head_tail._1
  def tail: FilteredStream[A] = _head_tail._2
}


class MappedStream[A, B](source: MyStream[A], f: A => B) extends MyStream[B] {
  override def isEmpty: Boolean = source.isEmpty
  lazy val head: B = f(source.head)
  lazy val tail: MyStream[B] = source.tail.map(f)
  override def map[B2](f2: B => B2): MyStream[B2] = MappedStream(this, f2)
}

object MyStream {
  def from[A](elem: A)(generator: A => A): MyStream[A] = GenStream[A](elem, generator)
}


object LazyStreamTest extends App {
  val naturals: MyStream[Int] = MyStream.from(0)((x: Int) => x + 1)
  println("First 5 naturals")
  naturals.takeAsList(5).foreach(println)

  val odds = naturals.filter( (x: Int) => x % 2 == 1 )
  println("First 10 odds")
  odds.takeAsList(10).foreach((x: Int) => println(s"Got odd element: ${x}"))

  val three = naturals.filter((x: Int) => x == 3)
  three.takeAsList(1).foreach((x: Int) => println(s"Got three: ${x}"))

}