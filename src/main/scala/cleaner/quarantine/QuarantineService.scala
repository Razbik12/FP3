package cleaner.quarantine

import cleaner.effect.{IO, IOResult}
import cleaner.model.*
import cleaner.search.RuleMatcher
import cleaner.storage.{FileService, HistoryService}
import java.nio.file.{Files, Path}
import java.util.UUID

case class QuarantineList(
  entries: List[QuarantineEntry],
  missing: List[String],
  unknownFiles: List[Path]
)

case class Restored(target: Path, backup: Option[QuarantineEntry])

class QuarantineService(config: AppConfig, state: StateService, history: HistoryService):
  private val matcher = new RuleMatcher(config)
  private val millisecondsPerDay = 86400000L

  private def stored(entry: QuarantineEntry): Path =
    config.quarantine.resolve(entry.id)

  // Объём вычисляется по уже загруженным записям состояния.
  def volume: Result[Long] =
    state.entries.map { entries =>
      entries.map(entry => entry.size).sum
    }

  private def volumeDetails: String =
    volume.fold(history.errorDetails, bytes => bytes.toString)

  def expired: IOResult[List[QuarantineEntry]] =
    IOResult.delay {
      state.entries.map { entries =>
        entries.filter { entry =>
          entry.status == EntryStatus.Active && entry.expiresAt <= System.currentTimeMillis()
        }
      }
    }

  def find(id: String): IOResult[QuarantineEntry] =
    IOResult.delay(findEntry(id))

  def findAll(ids: List[String]): IOResult[List[QuarantineEntry]] =
    IOResult.delay(Result.collect(ids)(findEntry))

  private def findEntry(id: String): Result[QuarantineEntry] =
    state.entries.flatMap { entries =>
      val found = entries.find(entry => entry.id == id)
      found.toRight(AppError.UnknownEntry(id))
    }

  def list(): IOResult[QuarantineList] =
    IOResult.delay {
      for
        entries <- state.entries
        paths <- FileService.children(config.quarantine)
      yield
        val missing = entries.filterNot { entry =>
          FileService.exists(stored(entry))
        }
        val ids = entries.map(entry => entry.id).toSet
        val unknown = paths.filterNot(path => ids.contains(path.getFileName.toString))
        QuarantineList(entries, missing.map(entry => entry.id), unknown)
    }

  private def space(path: Path, bytes: Long): Result[Unit] =
    for
      free <- Result.attempt(Files.getFileStore(path).getUsableSpace)
      _ <- Result.check(free >= bytes, AppError.NoSpace(path.toString))
    yield ()

  private def deadline(start: Long, days: Int): Result[Long] =
    val calculated = Result.attempt {
      val duration = Math.multiplyExact(days.toLong, millisecondsPerDay)
      Math.addExact(start, duration)
    }
    calculated.left.map(_ => AppError.InvalidDays)

  private def put(
    path: Path,
    root: Path,
    info: FileInfo,
    days: Int,
    rule: String,
    category: String
  ): Result[QuarantineEntry] =
    val now = System.currentTimeMillis()
    for
      _ <- Result.check(days >= 0, AppError.InvalidDays)
      _ <- Result.check(Files.isWritable(path.getParent), AppError.NoAccess(path.toString))
      _ <- space(config.quarantine, info.size)
      until <- deadline(now, days)
      entry = QuarantineEntry(
        id = UUID.randomUUID().toString,
        original = path,
        root = root,
        name = path.getFileName.toString,
        isDirectory = info.isDirectory,
        size = info.size,
        movedAt = now,
        retentionDays = days,
        expiresAt = until,
        rule = rule,
        category = category,
        fingerprint = info.fingerprint,
        status = EntryStatus.Pending,
        restoreTarget = None
      )
      // Сохраняем отметку о начале переноса до изменения файлов на диске.
      _ <- state.update(entry)
      destination = stored(entry)
      _ <- FileService.move(path, destination)
      moved <- FileService.info(destination)
      transferComplete = moved == info && !FileService.exists(path)
      _ <- Result.check(transferComplete, AppError.FileChanged(path.toString))
      active = entry.copy(status = EntryStatus.Active)
      _ <- state.update(active)
      _ <- state.verifySaved(active)
    yield active

  private def recheckAndMove(item: Candidate, forcedDays: Option[Int]): Result[QuarantineEntry] =
    val days = forcedDays.getOrElse(item.retentionDays)
    for
      info <- FileService.info(item.path)
      _ <- Result.check(info == item.info, AppError.FileChanged(item.path.toString))
      fits <- matcher.matches(item.rule, item.path, item.root, info)
      _ <- Result.check(fits, AppError.RuleChanged(item.path.toString))
      _ <- matcher.checkSafe(item.path, item.root, item.rule)
      entry <- put(item.path, item.root.path, info, days, item.rule.id, item.rule.category)
    yield entry

  private def moveAndLog(
    item: Candidate,
    days: Option[Int],
    operation: String
  ): (Candidate, Result[QuarantineEntry]) =
    val path = history.path(item)
    history.record("RECHECK", path, operationId = operation)
    val result = recheckAndMove(item, days)
    result match
      case Right(entry) =>
        val details = s"$path; id=${entry.id}; bytes=${entry.size}; days=${entry.retentionDays}"
        history.record("QUARANTINE_OK", details, operationId = operation)
      case Left(error) =>
        val details = s"$path; ${history.errorDetails(error)}"
        history.record("QUARANTINE_ERROR", details, "ERROR", operation)
    (item, result)

  def quarantine(
    items: List[Candidate],
    days: Option[Int],
    foundCount: Int
  ): IO[List[(Candidate, Result[QuarantineEntry])]] =
    IO.delay {
      val operation = UUID.randomUUID().toString
      val roots = items.map(item => item.root.id).distinct.mkString(",")
      val profiles = items.map(item => item.profile).distinct.mkString(",")
      val selected = items.map(item => s"${item.id}:${history.path(item)}").mkString(",")
      val details =
        s"roots=$roots; profiles=$profiles; found=$foundCount; " +
          s"selectedCount=${items.size}; selected=$selected"
      history.record("QUARANTINE_START", details, operationId = operation)

      val results = items.map(item => moveAndLog(item, days, operation))
      val successes = results.collect { case (_, Right(entry)) => entry }
      val errors = results.size - successes.size
      val status =
        if errors == 0 then "OK"
        else if successes.isEmpty then "ERROR"
        else "PARTIAL"
      val bytes = successes.map(entry => entry.size).sum
      val summary =
        s"$details; moved=${successes.size}; sourceBytes=$bytes; " +
          s"quarantineBytes=$volumeDetails; errors=$errors"
      history.record("QUARANTINE_END", summary, status, operation)
      results
    }

  // Перед восстановлением и удалением сверяем объект с записью состояния.
  private def verify(entry: QuarantineEntry): Result[Unit] =
    for
      _ <- Result.check(entry.status == EntryStatus.Active, AppError.NotActive(entry.id))
      path = stored(entry)
      info <- FileService.info(path)
      sameSize = info.size == entry.size
      sameType = info.isDirectory == entry.isDirectory
      sameFingerprint = info.fingerprint == entry.fingerprint
      _ <- Result.check(sameSize && sameType && sameFingerprint, AppError.FileChanged(path.toString))
    yield ()

  private def backup(target: Path, replace: Boolean): Result[Option[QuarantineEntry]] =
    if !FileService.exists(target) then Right(None)
    // Занятый путь можно освободить после подтверждения замены.
    else if !replace then Left(AppError.Occupied(target.toString))
    else
      for
        tree <- FileService.tree(target)
        _ <- Result.check(!tree.exists(matcher.protectedPath), AppError.Protected(target.toString))
        info <- FileService.info(target)
        // Освобождаем путь, сохранив прежний объект отдельной записью.
        entry <- put(
          target,
          target.getParent,
          info,
          config.defaultRetentionDays,
          "manual-replacement",
          "replacement-backup"
        )
      yield
        history.record("REPLACEMENT_BACKUP", "id=" + entry.id)
        Some(entry)

  def restore(id: String, target: Path, replace: Boolean): IOResult[Restored] = IOResult.delay {
    for
      e <- findEntry(id)
      _ <- verify(e)
      // проверяем путь назначения и доступ к родительской папке
      _ <- FileService.checkNoLinks(target)
      _ <- Result.check(!matcher.protectedPath(target), AppError.Protected(target.toString))
      parent <- Option(target.getParent).toRight(AppError.BadPath(target.toString))
      _ <- Result.check(Files.isDirectory(parent) && Files.isWritable(parent), AppError.NoAccess(parent.toString))
      _ <- space(parent, e.size)
      saved <- backup(target, replace)
      // сохраняем начало восстановления на случай прерывания
      restoring = e.copy(status = EntryStatus.Restoring, restoreTarget = Some(target))
      _ <- state.update(restoring)
      source = stored(e)
      _ <- FileService.move(source, target)
      // проверяем что объект появился на месте восстановления
      // и больше не находится в карантине
      info <- FileService.info(target)
      sameFile = info.size == e.size && info.fingerprint == e.fingerprint
      _ <- Result.check(!FileService.exists(source) && sameFile, AppError.FileChanged(target.toString))
      // запись больше не нужна в активном состоянии карантина
      _ <- state.remove(id)
    yield
      history.record("RESTORE", history.restoredDetails(e, target))
      Restored(target, saved)
  }

  def extend(id: String, days: Int): IOResult[QuarantineEntry] = IOResult.delay {
    for
      _ <- Result.check(days > 0, AppError.InvalidDays)
      e <- findEntry(id)
      _ <- Result.check(e.status == EntryStatus.Active, AppError.NotActive(id))
      // Для просроченной записи отсчёт начинается с текущего времени.
      start = math.max(System.currentTimeMillis(), e.expiresAt)
      until <- deadline(start, days)
      total <- Result.attempt(Math.addExact(e.retentionDays, days)).left.map(_ => AppError.InvalidDays)
      updated = e.copy(retentionDays = total, expiresAt = until)
      _ <- state.update(updated)
    yield
      history.record("EXTEND", s"id=$id; days=$days; until=$until")
      updated
  }

  private def deleteExpired(id: String): Result[Unit] =
    for
      entry <- findEntry(id)
      _ <- Result.check(entry.expiresAt <= System.currentTimeMillis(), AppError.NotExpired(id))
      _ <- verify(entry)
      _ <- state.update(entry.copy(status = EntryStatus.Deleting))
      path = stored(entry)
      _ <- FileService.deleteTree(path)
      _ <- Result.check(!FileService.exists(path), AppError.FileChanged(path.toString))
      _ <- state.remove(id)
    yield
      history.record("PURGE", s"id=$id; bytes=${entry.size}")

  // Меню вызывает удаление после подтверждения пользователя.
  def purge(items: List[QuarantineEntry]): IO[List[(QuarantineEntry, Result[Unit])]] =
    IO.delay {
      val results = items.map { item =>
        val result = deleteExpired(item.id)
        result match
          case Left(error) =>
            val details = s"id=${item.id}; ${history.errorDetails(error)}"
            history.record("PURGE_ERROR", details, "ERROR")
          case Right(_) => ()
        (item, result)
      }
      val deleted = results.collect { case (entry, Right(_)) => entry }
      val bytes = deleted.map(entry => entry.size).sum
      val errors = items.size - deleted.size
      val status = if errors == 0 then "OK" else "PARTIAL"
      val details =
        s"deleted=${deleted.size}; bytes=$bytes; errors=$errors; quarantineBytes=$volumeDetails"
      history.record("PURGE_END", details, status)
      results
    }
