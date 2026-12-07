package cleaner.model

import java.nio.file.Path

// Статус показывает, на каком этапе находится операция с файлом.
enum EntryStatus(val key: String):
  case Pending extends EntryStatus("pending")
  case Active extends EntryStatus("active")
  case Restoring extends EntryStatus("restoring")
  case Deleting extends EntryStatus("deleting")

// Сохранённые сведения об объекте, который можно проверить и восстановить.
case class QuarantineEntry(
  id: String,
  original: Path,
  root: Path,
  name: String,
  isDirectory: Boolean,
  size: Long,
  movedAt: Long,
  retentionDays: Int,
  expiresAt: Long,
  rule: String,
  category: String,
  fingerprint: String,
  status: EntryStatus,
  // Заполняется при начале восстановления.
  restoreTarget: Option[Path]
)
