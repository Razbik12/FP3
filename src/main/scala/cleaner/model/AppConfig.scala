package cleaner.model

import java.nio.file.Path

case class AppConfig(
  file: Path,
  quarantine: Path,
  stateFile: Path,
  logFile: Path,
  historyFile: Path,
  reportFile: Path,
  defaultProfile: String,
  defaultRetentionDays: Int,
  maximumDepth: Int,
  askExpired: Boolean,
  logFullPaths: Boolean,
  roots: List[SearchRoot],
  rules: List[Rule],
  profiles: List[Profile],
  exclusions: List[Exclusion],
  globalExclusions: List[String]
):
  def profile(id: String): Result[Profile] =
    val found = profiles.find(profile => profile.id == id)
    found.toRight(AppError.UnknownProfile(id))

  def rulesFor(profile: Profile): List[Rule] =
    rules.filter { rule =>
      val excluded = profile.excludedRules.contains(rule.id)
      val listedByName = profile.rules.contains(rule.id)
      val listedByCategory = profile.categories.contains(rule.category)
      rule.enabled && !excluded && (listedByName || listedByCategory)
    }

  // Защищаем в том числе всю папку, где хранится состояние.
  def technicalPaths: List[Path] =
    val stateDirectory = stateFile.getParent
    List(file, quarantine, stateDirectory, logFile, historyFile, reportFile)
