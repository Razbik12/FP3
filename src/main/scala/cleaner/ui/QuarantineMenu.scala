package cleaner.ui

import cleaner.config.ConfigService
import cleaner.effect.{IO, IOResult}
import cleaner.model.*
import cleaner.quarantine.QuarantineService
import cleaner.storage.{FileService, HistoryService}
import java.nio.file.Path
import java.time.Instant

class QuarantineMenu(
  service: QuarantineService,
  config: ConfigService,
  history: HistoryService,
  saveReport: () => IOResult[Unit]
):
  private case class Destination(path: Path, replace: Boolean = false)

  def show(): IOResult[Unit] =
    service.list().thenIO { list =>
      val heading =
        if list.entries.isEmpty then List("Подтверждённых записей нет.")
        else Nil

      val entries = list.entries.flatMap { entry =>
        val expires = Instant.ofEpochMilli(entry.expiresAt)
        val line = s"${entry.id} | ${entry.name} | ${entry.size} байт | " +
          s"до $expires | ${entry.status.key} | ${entry.original}"
        val missing = Option.when(list.missing.contains(entry.id)) {
          "  Данные записи отсутствуют."
        }
        val unfinished = Option.when(entry.status != EntryStatus.Active) {
          "  Незавершённая операция. Нужна ручная проверка."
        }
        List(line) ++ missing.toList ++ unfinished.toList
      }
      val unknown = list.unknownFiles.map(path => s"Неподтверждённый объект: $path")
      Console.lines(heading ++ entries ++ unknown)
    }

  private def destination(entry: QuarantineEntry): IOResult[Option[Destination]] =
    val occupied = IOResult.attempt(FileService.exists(entry.original))
    occupied.flatMap { exists =>
      if exists then resolveConflict(entry)
      else
        Input.optional("Путь для восстановления или Enter для исходного").flatMap {
          case None => IOResult.pure(Some(Destination(entry.original)))
          case Some(text) =>
            config.userPath(text).map(path => Some(Destination(path)))
        }
    }

  private def resolveConflict(entry: QuarantineEntry): IOResult[Option[Destination]] =
    val action = Input.choice(
      "Путь занят: name, folder, replace, cancel",
      "name" -> Conflict.Name,
      "folder" -> Conflict.Folder,
      "replace" -> Conflict.Replace,
      "cancel" -> Conflict.Cancel
    )
    action.flatMap {
      case Conflict.Cancel => IOResult.pure(None)
      case Conflict.Replace =>
        Input.confirm("Сохранить прежний объект в карантине и заменить?").map { yes =>
          Option.when(yes)(Destination(entry.original, replace = true))
        }
      case Conflict.Folder =>
        for
          text <- Input.ask("Другая папка")
          folder <- config.userPath(text)
        yield Some(Destination(folder.resolve(entry.name)))
      case Conflict.Name =>
        for
          name <- Input.ask("Новое имя без пути")
          parsed <- IOResult.fromResult(parseName(name))
        yield Some(Destination(entry.original.resolveSibling(parsed)))
    }

  private def parseName(name: String): Result[Path] =
    for
      parsed <- Result.attempt(Path.of(name)).left.map(_ => AppError.BadPath(name))
      ordinaryName = name.nonEmpty && name != "." && name != ".."
      singlePart = parsed.getRoot == null && parsed.getNameCount == 1
      noSeparators = !name.contains("/") && !name.contains("\\")
      _ <- Result.check(ordinaryName && singlePart && noSeparators, AppError.BadPath(name))
    yield parsed

  private def warnIfExpired(e: QuarantineEntry): IO[Unit] =
    IO.delay(e.expiresAt <= System.currentTimeMillis()).flatMap { expired =>
      if expired then Console.line("Срок истёк. Файл ещё можно восстановить.") else IO.pure(())
    }

  private def restoreTo(e: QuarantineEntry, path: Path, replace: Boolean): IOResult[Unit] =
    for
      _ <- IOResult.fromIO(warnIfExpired(e))
      result <- service.restore(e.id, path, replace)
      backup = result.backup.toList.map(entry =>
        "Прежний объект сохранён в карантине: " + entry.id)
      restored = "Восстановлено: " + result.target
      _ <- IOResult.fromIO(Console.lines(backup :+ restored))
      _ <- saveReport()
    yield ()

  def restore(): IOResult[Unit] =
    for
      _ <- show()
      id <- Input.ask("Полный номер записи")
      entry <- service.find(id)
      target <- destination(entry)
      _ <- target match
        case None => IOResult.pure(())
        case Some(place) => restoreTo(entry, place.path, place.replace)
    yield ()

  def extend(): IOResult[Unit] =
    val update = for
      id <- Input.ask("Полный номер записи")
      days <- Input.integer("На сколько дней")
      entry <- service.extend(id, days)
    yield entry
    update.thenIO(e => Console.line("Новый срок: " + Instant.ofEpochMilli(e.expiresAt)))

  private def purgeConfirmed(items: List[QuarantineEntry]): IOResult[Unit] =
    IOResult.fromIO(service.purge(items)).thenIO { results =>
      val deleted = results.collect { case (e, Right(_)) => e }
      val errors = results.collect { case (e, Left(error)) => s"${e.id}: ${error.message}" }
      val bytes = deleted.map(entry => entry.size).sum
      val summary = s"Удалено объектов: ${deleted.size}; освобождено байт: $bytes; ошибок: ${errors.size}"
      Console.lines(errors :+ summary)
    }.flatMap(_ => saveReport())

  private def purge(items: List[QuarantineEntry]): IOResult[Unit] =
    if items.isEmpty then IOResult.fromIO(Console.line("Нет подходящих записей."))
    else
      for
        _ <- IOResult.fromIO(Console.lines(items.map(e => s"${e.id} | ${e.name} | ${e.size} байт")))
        yes <- Input.confirm("Удалить эти объекты окончательно?")
        _ <- if yes then purgeConfirmed(items) else IOResult.pure(())
      yield ()

  def purgeSelected(): IOResult[Unit] =
    for
      text <- Input.ask("Полные номера через запятую")
      items <- service.findAll(Input.ids(text))
      _ <- purge(items)
    yield ()

  private def expiredAction(items: List[QuarantineEntry]): IOResult[Unit] =
    Input.choice("list — список, all — удалить все, ids — выбрать, extend — продлить, Enter — оставить",
      "list" -> ExpiredAction.ListEntries, "all" -> ExpiredAction.DeleteAll, "ids" -> ExpiredAction.DeleteIds,
      "extend" -> ExpiredAction.Extend, "" -> ExpiredAction.Keep).flatMap {
      case ExpiredAction.Keep => IOResult.pure(())
      case ExpiredAction.ListEntries => IOResult.fromIO(Console.lines(items.map(e =>
        s"${e.id} | ${e.original} | до ${Instant.ofEpochMilli(e.expiresAt)}")))
      case ExpiredAction.Extend => extend()
      case ExpiredAction.DeleteAll => purge(items)
      case ExpiredAction.DeleteIds =>
        for
          text <- Input.ask("Полные номера через запятую")
          chosen <- IOResult.fromResult {
            Result.collect(Input.ids(text)) { id =>
              items.find(entry => entry.id == id).toRight(AppError.UnknownEntry(id))
            }
          }
          _ <- purge(chosen)
        yield ()
    }

  private def showExpiration(items: List[QuarantineEntry]): IOResult[Unit] =
    if items.isEmpty then IOResult.fromIO(Console.line("Просроченных записей нет."))
    else
      val summary = IO.delay {
        val oldest = (System.currentTimeMillis() - items.map(_.movedAt).min) / 86400000L
        s"Просрочено: ${items.size}; объём: ${items.map(_.size).sum} байт; старейшему объекту $oldest дней"
      }
      IOResult.fromIO(summary.flatMap(Console.line)).flatMap(_ => expiredAction(items))

  def expired(): IOResult[Unit] =
    service.expired.flatMap { items =>
      IOResult.fromIO(history.recordIO("EXPIRED_CHECK", "count=" + items.size))
        .flatMap(_ => showExpiration(items))
    }
