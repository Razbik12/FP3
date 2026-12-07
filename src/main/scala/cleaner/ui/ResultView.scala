package cleaner.ui

import cleaner.effect.IO
import cleaner.model.Candidate
import java.time.Instant

class ResultView:
  def show(items: List[Candidate], group: Group, sort: Sort, filter: Option[String]): IO[Unit] =
    val filtered = items.filter { candidate =>
      filter.forall { text =>
        candidate.relative.contains(text) || candidate.rule.category == text
      }
    }
    val sorted = sort match
      case Sort.Size => filtered.sortBy(candidate => -candidate.info.size)
      case Sort.Age => filtered.sortBy(candidate => candidate.info.modified)
      case Sort.Category => filtered.sortBy(candidate => candidate.rule.category)
      case Sort.Path => filtered.sortBy(candidate => candidate.path.toString)

    val groups = group match
      case Group.Root => sorted.groupBy(candidate => candidate.root.id)
      case Group.Rule => sorted.groupBy(candidate => candidate.rule.id)
      case Group.Category => sorted.groupBy(candidate => candidate.rule.category)

    val groupLines = groups.toList.sortBy(_._1).flatMap { case (name, members) =>
      val bytes = members.map(candidate => candidate.info.size).sum
      val title = s"\n$name: ${members.size} объектов, $bytes байт"
      val lines = members.map { candidate =>
        s"${candidate.id} | ${candidate.info.size} байт | ${candidate.relative}"
      }
      title :: lines
    }
    val totalBytes = sorted.map(candidate => candidate.info.size).sum
    val summary = s"Всего: ${sorted.size} объектов, $totalBytes байт"
    Console.lines(groupLines :+ summary)

  def details(candidate: Candidate): IO[Unit] =
    val itemType = if candidate.info.isDirectory then "каталог" else "файл"
    val modified = Instant.ofEpochMilli(candidate.info.modified)
    val otherRules = candidate.otherRules.mkString(", ")
    val lines = List(
      s"Объект: ${candidate.id}",
      s"Путь: ${candidate.path}",
      s"Точка: ${candidate.root.id}",
      s"Тип: $itemType",
      s"Размер: ${candidate.info.size} байт",
      s"Изменён: $modified",
      s"Категория: ${candidate.rule.category}",
      s"Правило: ${candidate.rule.name}",
      s"Другие правила: $otherRules",
      s"Хранить дней: ${candidate.retentionDays}",
      s"Причина: ${candidate.reason}"
    )
    Console.lines(lines ++ candidate.warnings)
