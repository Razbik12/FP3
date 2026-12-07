package cleaner.effect

import cleaner.model.{AppError, Result}

// Result[A] означает Either[AppError, A].
// IOResult откладывает вычисление этого результата.
final class IOResult[A](val io: IO[Result[A]]):
  def map[B](change: A => B): IOResult[B] =
    val changed = io.map { result =>
      result.map(change)
    }
    new IOResult(changed)

  def flatMap[B](next: A => IOResult[B]): IOResult[B] =
    val combined = io.flatMap {
      case Left(error) => IO.pure[Result[B]](Left(error))
      case Right(value) => next(value).io
    }
    new IOResult(combined)

  def thenIO[B](next: A => IO[B]): IOResult[B] =
    flatMap { value =>
      IOResult.fromIO(next(value))
    }

object IOResult:
  def pure[A](value: A): IOResult[A] =
    fromResult(Right(value))

  def fail[A](error: AppError): IOResult[A] =
    fromResult(Left(error))

  def fromResult[A](result: Result[A]): IOResult[A] =
    new IOResult(IO.pure(result))

  def fromIO[A](io: IO[A]): IOResult[A] =
    val successful = io.map[Result[A]](value => Right(value))
    new IOResult(successful)

  def delay[A](action: => Result[A]): IOResult[A] =
    new IOResult(IO.delay(action))

  def attempt[A](action: => A): IOResult[A] =
    delay {
      Result.attempt(action)
    }
