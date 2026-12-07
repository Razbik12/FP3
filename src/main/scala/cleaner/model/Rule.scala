package cleaner.model

// Все заданные условия правила должны выполняться одновременно.
// Среди масок одного списка достаточно одного совпадения.
case class Rule(
  id: String,
  name: String,
  description: Option[String],
  category: String,
  targetType: String,
  exactName: Option[String],
  patterns: List[String],
  regex: Option[String],
  extension: Option[String],
  relativePattern: Option[String],
  parentContains: List[String],
  contains: List[String],
  minimumAgeHours: Long,
  minimumSize: Long,
  maximumSize: Option[Long],
  retentionDays: Option[Int],
  priority: Int,
  enabled: Boolean
):
  // При одинаковом приоритете первым идёт правило с большим числом условий.
  def specificity: Int =
    val configuredConditions = List(
      exactName.nonEmpty,
      patterns.nonEmpty,
      regex.nonEmpty,
      extension.nonEmpty,
      relativePattern.nonEmpty,
      parentContains.nonEmpty,
      contains.nonEmpty,
      minimumAgeHours > 0,
      minimumSize > 0,
      maximumSize.exists(size => size < Long.MaxValue),
      targetType != "any"
    )
    configuredConditions.count(isConfigured => isConfigured)
