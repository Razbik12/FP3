package cleaner.storage

import cleaner.effect.IOResult
import cleaner.model.*
import cleaner.quarantine.QuarantineService
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}

class ReportService(config: AppConfig, history: HistoryService):
  private def line(text: StringBuilder, value: String): Unit =
    text.append(value).append('\n')

  private def writeCandidates(text: StringBuilder, candidates: List[Candidate]): Unit =
    val categories = candidates.groupBy(candidate => candidate.rule.category)
    for (category, items) <- categories.toList.sortBy(_._1) do
      val bytes = items.map(candidate => candidate.info.size).sum
      line(text, s"$category: ${items.size} объектов, $bytes байт")

    line(text, "")
    line(text, "НАЙДЕННЫЕ ОБЪЕКТЫ")
    for item <- candidates do
      val details =
        s"${item.id} | ${item.path} | ${item.info.size} байт | ${item.rule.id} | " +
          s"${item.retentionDays} дней | ${item.reason}"
      line(text, details)
      for warning <- item.warnings do
        line(text, "Предупреждение: " + warning)

  private def writeScan(text: StringBuilder, scan: ScanResult): Unit =
    val bytes = scan.candidates.map(candidate => candidate.info.size).sum
    line(text, "Точки: " + scan.roots.mkString(", "))
    line(text, "Профили: " + scan.profiles.mkString(", "))
    line(text, "Проверено: " + scan.checked)
    line(text, "Найдено: " + scan.candidates.size)
    line(text, s"Предполагаемый объём: $bytes байт")
    writeCandidates(text, scan.candidates)

    line(text, "")
    line(text, "ПРОПУСКИ И ОШИБКИ ДОСТУПА")
    for item <- scan.skipped do
      val reason = item.reason match
        case SkipReason.DepthLimit => "Достигнута заданная глубина"
        case SkipReason.Failed(error) => error.message
      line(text, s"${item.path} — $reason")

    line(text, "")
    line(text, "ПРЕДУПРЕЖДЕНИЯ")
    line(text, scan.warnings.mkString("\n"))

  private def reportText(lastScan: Option[ScanResult], volume: Result[Long]): String =
    val text = new StringBuilder
    line(text, "ОТЧЁТ TEMPORARY CLEANER")
    lastScan match
      case None => line(text, "Поиск ещё не запускался.")
      case Some(scan) => writeScan(text, scan)

    line(text, "")
    line(text, "ОПЕРАЦИИ ТЕКУЩЕГО ЗАПУСКА")
    line(text, history.session.mkString("\n"))

    val volumeDescription = volume match
      case Left(error) => error.message
      case Right(bytes) => s"$bytes байт по записям состояния"
    line(text, "")
    line(text, "КАРАНТИН: " + volumeDescription)
    text.toString

  def save(lastScan: Option[ScanResult], quarantine: QuarantineService): IOResult[Path] =
    val path = config.reportFile
    for
      text <- IOResult.attempt(reportText(lastScan, quarantine.volume))
      _ <- IOResult.delay(FileService.checkNoLinks(path))
      _ <- IOResult.attempt {
        Files.createDirectories(path.getParent)
        Files.writeString(path, text, UTF_8)
      }
      _ <- IOResult.fromIO(history.recordIO("REPORT", "Отчёт сохранён"))
    yield path
