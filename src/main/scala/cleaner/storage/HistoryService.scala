package cleaner.storage

import cleaner.effect.{IO, IOResult}
import cleaner.model.*
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardOpenOption}
import java.time.Instant
import java.util.UUID
import scala.collection.mutable.ListBuffer
import scala.jdk.CollectionConverters.*

// Один формат записи используется для истории, журнала и отчёта.
class HistoryService(config: AppConfig):
  val session = ListBuffer.empty[String]
  private val errors = ListBuffer.empty[AppError]

  def takeErrors(): List[AppError] =
    val savedErrors = errors.toList
    errors.clear()
    savedErrors

  def errorDetails(error: AppError): String =
    if config.logFullPaths then error.message
    else error.productPrefix

  private def append(file: Path, line: String): Result[Unit] =
    for
      _ <- FileService.checkNoLinks(file)
      _ <- Result.attempt {
        Files.createDirectories(file.getParent)
        val row = line + System.lineSeparator()
        Files.writeString(
          file,
          row,
          StandardCharsets.UTF_8,
          StandardOpenOption.CREATE,
          StandardOpenOption.APPEND
        )
      }
    yield ()

  // Сканер и карантин вызывают этот метод внутри своих блоков IO.
  private[cleaner] def record(
    action: String,
    details: String,
    status: String = "OK",
    operationId: String = ""
  ): Unit =
    val time = Instant.now().toString
    val id = if operationId.isEmpty then UUID.randomUUID().toString else operationId
    val fields = List(time, id, action, status, details)
    val cleanFields = fields.map { field =>
      field.replace('\t', ' ').replace('\n', ' ').replace('\r', ' ')
    }
    val line = cleanFields.mkString("\t")
    session += line

    for file <- List(config.historyFile, config.logFile) do
      append(file, line) match
        case Left(error) => errors += error
        case Right(_) => ()

  def recordIO(action: String, details: String, status: String = "OK"): IO[Unit] =
    IO.delay {
      record(action, details, status)
    }

  def readRows(): IOResult[List[List[String]]] =
    IOResult.delay {
      val file = config.historyFile
      if !FileService.exists(file) then Right(Nil)
      else
        for
          _ <- FileService.checkNoLinks(file)
          rows <- Result.attempt(Files.readAllLines(file, StandardCharsets.UTF_8))
        yield
          // -1 оставляет пустые поля в конце записи.
          rows.asScala.toList.map(row => row.split("\t", -1).toList)
    }

  def path(candidate: Candidate): String =
    if config.logFullPaths then candidate.path.toString
    else candidate.root.id + ":" + candidate.relative

  // Используется в той же отложенной операции, которая восстанавливает объект.
  def restoredDetails(entry: QuarantineEntry, target: Path): String =
    val root = config.roots.find(root => root.path == entry.root)
    val rootId = root.map(root => root.id).getOrElse("original-root")

    def display(path: Path): String =
      if config.logFullPaths then path.toString
      else rootId + ":" + entry.root.relativize(path).toString

    val rootText = if config.logFullPaths then entry.root.toString else rootId
    val objectType = if entry.isDirectory then "directory" else "file"
    List(
      "id=" + entry.id,
      "original=" + display(entry.original),
      "root=" + rootText,
      "name=" + entry.name,
      "type=" + objectType,
      "bytes=" + entry.size,
      "movedAt=" + Instant.ofEpochMilli(entry.movedAt),
      "days=" + entry.retentionDays,
      "expiresAt=" + Instant.ofEpochMilli(entry.expiresAt),
      "rule=" + entry.rule,
      "category=" + entry.category,
      "fingerprint=" + entry.fingerprint,
      "status=restored",
      "target=" + display(target),
      "restoredAt=" + Instant.now()
    ).mkString("; ")
