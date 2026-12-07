package cleaner.model

// Профиль editors включает правила для файлов редакторов.
// Профиль full включает правила всех категорий.
case class Profile(
  id: String,
  rules: List[String],
  categories: List[String],
  excludedRules: List[String],
  // Если срок профиля пуст, поиск использует срок правила.
  retentionDays: Option[Int],
  maximumSize: Option[Long]
)
