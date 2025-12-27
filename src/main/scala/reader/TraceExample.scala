package reader

import cats.data.Reader
import cats.data.Writer
import cats.data.State


object TraceExample extends App {
  type TraceId = String

  def isAdmin(name: String): Boolean = {
    name == "root" || name == "Administrator"
  }

  object Explicit {
    def log(msg: String, traceId: TraceId): Unit = {
      println(s"LOG - $msg - TRACE: $traceId")
    }

    def process(name: String, traceId: TraceId): Unit = {
      if (isAdmin(name)) {
        println(s"Hello administrator")
      } else {
        log("non-admin usage detected", traceId)
        println(s"Hello $name, you peasant")
      }
    }

    def program(name: String, traceId: TraceId): Unit = {
      log("start", traceId)
      process(name, traceId)
      log("finish", traceId)
    }
  }

  object Implicit {
    def log(msg: String): Reader[TraceId, Unit] =
      Reader { traceId =>
        println(s"LOG - $msg - TRACE: $traceId")
      }

    def process(name: String): Reader[TraceId, Unit] = {
      if (isAdmin(name)) {
        Reader { (_: TraceId) => println(s"Hello administrator") }
      } else {
        for {
          _ <- log("non-admin usage detected")
          _ <- Reader { (_: TraceId) => println(s"Hello $name, you peasant") }
        } yield ()
      }
    }

    def program(name: String): Reader[TraceId, Unit] =
      for {
        _ <- log("start")
        _ <- process(name)
        _ <- log("finish")
      } yield ()
  }

  val name = "Alice"
  val traceIdAlpha = "a45d2e"
  val traceIdBeta = "9ec1bb"

  println(s"----------------------------------------------------------------------")
  println(s"Explicit: Alice")
  Explicit.program("Alice", traceIdAlpha)

  println(s"----------------------------------------------------------------------")
  println(s"Explicit: root")
  Explicit.program("root", traceIdBeta)

  println(s"----------------------------------------------------------------------")
  println(s"Implicit: Alice")
  val aliceReaderProgram = Implicit.program("Alice")
  aliceReaderProgram.run(traceIdAlpha)

  println(s"----------------------------------------------------------------------")
  println(s"Implicit: root")
  val rootReaderProgram = Implicit.program("root")
  rootReaderProgram.run(traceIdBeta)

  println(s"----------------------------------------------------------------------")
}

import cats.Monad
/*
object A {
  def process[F[_] : Monad](name: String): F[Unit] = {
    if (isAdmin(name)) {
      Monad[F].pure(println(s"Hello administrator"))
    } else {
      for {
        _ <- log[F]("non-admin usage detected")
        _ <- Monad[F].pure(println(s"Hello $name, you peasant"))
      } yield ()
    }
  }
}
*/