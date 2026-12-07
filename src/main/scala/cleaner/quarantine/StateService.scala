package cleaner.quarantine

import cleaner.effect.IO
import cleaner.model.*
import cleaner.storage.{Fields, FileService, PropertyFiles}
import java.nio.file.{Path, Paths}
import java.util.Properties

object StateService:
  def open(config: AppConfig): IO[StateService] =
    IO.delay {
      val state = new StateService(config)
      state.loaded = state.read()
      state
    }

// QuarantineService вызывает операции с файлом состояния внутри IO.
class StateService private (config: AppConfig):
  private var loaded: Result[List[QuarantineEntry]] = Right(Nil)

  def entries: Result[List[QuarantineEntry]] =
    loaded

  def verifySaved(entry: QuarantineEntry): Result[Unit] =
    loaded = read().flatMap { entries =>
      val error = AppError.DamagedState("Нет сохранённой записи " + entry.id)
      Result.check(entries.contains(entry), error).map(_ => entries)
    }
    loaded.map(_ => ())

  private def read(): Result[List[QuarantineEntry]] =
    val file = config.stateFile
    if !FileService.exists(file) then Right(Nil)
    else
      val result = for
        _ <- FileService.checkNoLinks(file)
        properties <- Result.attempt(PropertyFiles.read(file))
        fields = new Fields(properties)
        version <- fields.required("version")
        _ <- Result.check(version == "1", AppError.BadConfig("Версия состояния"))
        ids = fields.list("entries")
        countText <- fields.required("count")
        count <- countText.toIntOption.toRight(AppError.BadNumber(countText))
        validList = count == ids.size && ids == ids.distinct
        _ <- Result.check(validList, AppError.BadConfig("Список записей"))
        entries <- Result.collect(ids)(id => decode(properties, fields, id))
      yield entries
      result.left.map(error => AppError.DamagedState(error.message))

  private def validOriginal(original: Path, root: Path, name: String): Boolean =
    val normalizedOriginal = original.isAbsolute && original.normalize() == original
    val normalizedRoot = root.isAbsolute && root.normalize() == root
    val insideRoot = original.startsWith(root) && original != root
    val correctName = Option(original.getFileName).exists(part => part.toString == name)
    normalizedOriginal && normalizedRoot && insideRoot && correctName

  private def decode(properties: Properties, fields: Fields, id: String): Result[QuarantineEntry] =
    val prefix = id + "."

    def field(name: String): Result[String] =
      fields.required(prefix + name)

    def number(name: String): Result[Long] =
      field(name).flatMap { value =>
        value.toLongOption.toRight(AppError.BadNumber(value))
      }

    def path(name: String): Result[Path] =
      field(name).flatMap(value => Result.attempt(Paths.get(value)))

    val targetKey = prefix + "restoreTarget"
    for
      _ <- Result.check(id.matches("[0-9a-f-]{36}"), AppError.BadConfig("Номер записи"))
      original <- path("original")
      root <- path("root")
      name <- field("name")
      _ <- Result.check(validOriginal(original, root, name), AppError.BadPath(original.toString))
      directoryText <- field("directory")
      directory <- directoryText.toBooleanOption.toRight(AppError.BadBoolean(directoryText))
      size <- number("size")
      moved <- number("moved")
      daysText <- field("days")
      days <- daysText.toIntOption.toRight(AppError.BadNumber(daysText))
      expires <- number("expires")
      rule <- field("rule")
      category <- field("category")
      fingerprint <- field("fingerprint")
      key <- field("status")
      knownStatus = EntryStatus.values.find(status => status.key == key)
      status <- knownStatus.toRight(AppError.BadConfig("Состояние записи: " + key))
      validNumbers = size >= 0 && days >= 0 && moved >= 0 && expires >= moved
      validFingerprint = fingerprint.matches("[0-9a-f]{64}")
      _ <- Result.check(validNumbers && validFingerprint, AppError.BadConfig("Метаданные записи"))
      _ <- Result.check(properties.containsKey(targetKey), AppError.BadConfig("Нет поля restoreTarget"))
      target <- Result.attempt(fields.optional(targetKey).map(value => Paths.get(value)))
      canRestore = status != EntryStatus.Restoring || target.exists(path => path.isAbsolute)
      _ <- Result.check(canRestore, AppError.BadConfig("Нет пути восстановления"))
    yield QuarantineEntry(
      id = id,
      original = original,
      root = root,
      name = name,
      isDirectory = directory,
      size = size,
      movedAt = moved,
      retentionDays = days,
      expiresAt = expires,
      rule = rule,
      category = category,
      fingerprint = fingerprint,
      status = status,
      restoreTarget = target
    )

  private def writeEntry(properties: Properties, entry: QuarantineEntry): Unit =
    val values = List(
      "original" -> entry.original.toString,
      "root" -> entry.root.toString,
      "name" -> entry.name,
      "directory" -> entry.isDirectory.toString,
      "size" -> entry.size.toString,
      "moved" -> entry.movedAt.toString,
      "days" -> entry.retentionDays.toString,
      "expires" -> entry.expiresAt.toString,
      "rule" -> entry.rule,
      "category" -> entry.category,
      "fingerprint" -> entry.fingerprint,
      "status" -> entry.status.key,
      "restoreTarget" -> entry.restoreTarget.map(path => path.toString).getOrElse("")
    )
    for (name, value) <- values do
      properties.setProperty(entry.id + "." + name, value)

  private def save(items: List[QuarantineEntry]): Result[Unit] =
    val properties = new Properties()
    val ids = items.map(entry => entry.id).mkString(";")
    properties.setProperty("version", "1")
    properties.setProperty("entries", ids)
    properties.setProperty("count", items.size.toString)
    for entry <- items do
      writeEntry(properties, entry)

    for
      _ <- FileService.checkNoLinks(config.stateFile)
      _ <- Result.attempt(PropertyFiles.save(config.stateFile, properties))
    yield
      loaded = Right(items)

  def update(entry: QuarantineEntry): Result[Unit] =
    entries.flatMap { items =>
      val remaining = items.filterNot(item => item.id == entry.id)
      save(remaining :+ entry)
    }

  def remove(id: String): Result[Unit] =
    entries.flatMap { items =>
      val remaining = items.filterNot(item => item.id == id)
      save(remaining)
    }
