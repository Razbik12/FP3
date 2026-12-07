package cleaner.model

// Исключение задаёт объекты, которые нужно пропустить.
// scope, если задан, ограничивает область действия маской пути.
case class Exclusion(
  id: String,
  kind: String,
  value: String,
  scope: Option[String]
)
