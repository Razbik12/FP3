package cleaner

import cleaner.config.ConfigService
import cleaner.effect.{IO, IOResult}
import cleaner.model.*
import cleaner.quarantine.StateService
import cleaner.storage.FileService
import cleaner.ui.{Console, ConsoleMenu}
import java.nio.channels.{FileChannel, OverlappingFileLockException}
import java.nio.file.{Files, Path, Paths, StandardOpenOption}

object Main:
  private def runWithLock(channel: FileChannel, program: => IO[Unit]): IOResult[Unit] =
    val lock = IOResult.delay {
      try
        val acquired = Option(channel.tryLock())
        acquired.toRight(AppError.AlreadyRunning)
      catch
        case _: OverlappingFileLockException => Left(AppError.AlreadyRunning)
    }
    lock.flatMap { acquired =>
      val release = IO.delay {
        acquired.release()
      }
      IOResult.fromIO(program.guarantee(release))
    }

  // Блокировку держим до завершения меню, включая выход по концу ввода.
  private def withLock(path: Path, program: => IO[Unit]): IOResult[Unit] =
    val open = IOResult.attempt {
      FileChannel.open(path, StandardOpenOption.CREATE, StandardOpenOption.WRITE)
    }
    open.flatMap { channel =>
      val close = IO.delay {
        channel.close()
      }
      val lockedProgram = runWithLock(channel, program)
      new IOResult(lockedProgram.io.guarantee(close))
    }

  private def openMenu(service: ConfigService, config: AppConfig): IO[Unit] =
    for
      state <- StateService.open(config)
      _ <- new ConsoleMenu(service, config, state).run()
    yield ()

  private def program(args: Array[String]): IOResult[Unit] =
    val fileName = args.headOption.getOrElse("config.properties")
    for
      path <- IOResult.attempt(Paths.get(fileName).toAbsolutePath.normalize())
      service = new ConfigService(path)
      config <- service.load()
      lockPath = config.stateFile.resolveSibling("application.lock")
      _ <- IOResult.delay(FileService.checkNoLinks(lockPath))
      _ <- IOResult.attempt(Files.createDirectories(lockPath.getParent))
      _ <- withLock(lockPath, openMenu(service, config))
    yield ()

  def main(args: Array[String]): Unit =
    val start = program(args).io.attempt
    val showResult = start.flatMap {
      case Left(exception) =>
        val error = Result.fileError(exception)
        Console.line("Ошибка запуска: " + error.message)
      case Right(Left(error)) =>
        Console.line("Ошибка запуска: " + error.message)
      case Right(Right(_)) =>
        IO.pure(())
    }
    showResult.unsafeRun()
