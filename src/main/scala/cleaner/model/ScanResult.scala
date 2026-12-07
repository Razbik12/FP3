package cleaner.model

import java.nio.file.Path

// Причина, по которой не удалось проверить путь или пройти глубже.
enum SkipReason:
  case DepthLimit
  case Failed(error: AppError)

case class Skipped(
  path: Path,
  reason: SkipReason
)

// Результат поиска для меню и отчёта.
case class ScanResult(
  candidates: List[Candidate],
  checked: Long,
  roots: List[String],
  profiles: List[String],
  skipped: List[Skipped],
  warnings: List[String]
)
