package cleaner.model

import java.nio.file.Path

// Папка поиска, её профиль, глубина обхода и дополнительные исключения.
case class SearchRoot(
  id: String,
  name: String,
  path: Path,
  profile: String,
  depth: Int,
  enabled: Boolean,
  exclusions: List[String]
)
