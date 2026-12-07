package cleaner.effect

import scala.util.control.NonFatal
import scala.util.control.TailCalls.{TailRec, done, tailcall}

// IO хранит действие. Создание IO не запускает это действие.
final class IO[A] private (private val step: () => TailRec[A]):
  def map[B](change: A => B): IO[B] =
    flatMap { value =>
      IO.pure(change(value))
    }

  def flatMap[B](next: A => IO[B]): IO[B] =
    new IO(() =>
      // TailCalls выполняет длинную цепочку по шагам и бережёт стек.
      val firstStep = tailcall(step())
      firstStep.flatMap { value =>
        val nextAction = next(value)
        nextAction.step()
      }
    )

  // Например, для закрытия файла и освобождения блокировки.
  def guarantee(cleanup: IO[Unit]): IO[A] =
    IO.delay {
      try step().result
      finally cleanup.step().result
    }

  def attempt: IO[Either[Throwable, A]] =
    IO.delay {
      try
        val value = step().result
        Right(value)
      catch
        case NonFatal(error) => Left(error)
    }

  def unsafeRun(): A =
    step().result

object IO:
  def pure[A](value: A): IO[A] =
    new IO(() => done(value))

  // Параметр => A вычисляется внутри step, когда действие запускают.
  def delay[A](action: => A): IO[A] =
    new IO(() => done(action))

  def foreach[A](items: List[A])(run: A => IO[Unit]): IO[Unit] =
    items match
      case Nil => pure(())
      case first :: rest =>
        delay(run(first)).flatMap { action =>
          for
            _ <- action
            _ <- foreach(rest)(run)
          yield ()
        }
