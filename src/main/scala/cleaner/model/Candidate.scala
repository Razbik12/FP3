package cleaner.model

import java.nio.file.Path

// Данные для сравнения объекта до и после переноса.
case class FileInfo(
  size: Long,
  modified: Long,
  isDirectory: Boolean,
  fingerprint: String
)

// Найденный файл или каталог вместе с правилом, которое к нему подошло.
case class Candidate(
  id: Int,
  path: Path,
  root: SearchRoot,
  profile: String,
  relative: String,
  info: FileInfo,
  rule: Rule,
  otherRules: List[String],
  retentionDays: Int,
  reason: String,
  warnings: List[String]
)
