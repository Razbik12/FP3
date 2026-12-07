package cleaner.config

import cleaner.effect.IOResult
import cleaner.model.*
import cleaner.storage.{Fields, FileService, PropertyFiles}
import java.nio.file.{Path, Paths}
import java.util.Properties

class ConfigService(val file: Path):
  def userPath(value: String): IOResult[Path] =
    IOResult.delay {
      resolvePath(value)
    }

  private def resolvePath(value: String): Result[Path] =
    if value.isBlank then
      Left(AppError.BadPath(value))
    else
      // Например, demo считается от папки config.properties.
      val expanded =
        if value == "~" || value.startsWith("~/") then
          System.getProperty("user.home") + value.drop(1)
        else value

      val resolved = Result.attempt {
        val path = Paths.get(expanded)
        file.getParent.resolve(path).normalize()
      }
      resolved.left.map(_ => AppError.BadPath(value))

  private def readProperties(): IOResult[Properties] =
    for
      _ <- IOResult.delay(FileService.checkNoLinks(file))
      properties <- IOResult.attempt(PropertyFiles.read(file))
    yield properties

  private def readConfig(properties: Properties): IOResult[AppConfig] =
    for
      config <- IOResult.delay(parse(new Fields(properties)))
      _ <- ConfigCheck.validate(config)
    yield config

  def load(): IOResult[AppConfig] =
    for
      properties <- readProperties()
      config <- readConfig(properties)
    yield config

  private def readPath(fields: Fields, key: String): Result[Path] =
    fields.required(key).flatMap(resolvePath)

  private def readRoot(
    fields: Fields,
    id: String,
    defaultDepth: Int,
    defaultProfile: String
  ): Result[SearchRoot] =
    val prefix = s"root.$id."
    for
      folder <- readPath(fields, prefix + "path")
      depth <- fields.integer(prefix + "depth", defaultDepth)
      enabled <- fields.bool(prefix + "enabled", true)
    yield SearchRoot(
      id = id,
      name = fields.text(prefix + "name", id),
      path = folder,
      profile = fields.text(prefix + "profile", defaultProfile),
      depth = depth,
      enabled = enabled,
      exclusions = fields.list(prefix + "exclusions")
    )

  private def readRule(fields: Fields, id: String): Result[Rule] =
    val prefix = s"rule.$id."
    for
      category <- fields.required(prefix + "category")
      age <- fields.number(prefix + "minimumAgeHours", 0)
      minimum <- fields.number(prefix + "minimumSize", 0)
      maximum <- fields.optionalSize(prefix + "maximumSize")
      days <- fields.days(prefix + "retentionDays")
      priority <- fields.integer(prefix + "priority", 0)
      enabled <- fields.bool(prefix + "enabled", true)
    yield Rule(
      id = id,
      name = fields.text(prefix + "name", id),
      description = fields.optional(prefix + "description"),
      category = category,
      targetType = fields.text(prefix + "type", "file"),
      exactName = fields.optional(prefix + "exactName"),
      patterns = fields.list(prefix + "patterns"),
      regex = fields.optional(prefix + "regex"),
      extension = fields.optional(prefix + "extension"),
      relativePattern = fields.optional(prefix + "relativePattern"),
      parentContains = fields.list(prefix + "parentContains"),
      contains = fields.list(prefix + "contains"),
      minimumAgeHours = age,
      minimumSize = minimum,
      maximumSize = maximum,
      retentionDays = days,
      priority = priority,
      enabled = enabled
    )

  private def readProfile(fields: Fields, id: String): Result[Profile] =
    val prefix = s"profile.$id."
    for
      days <- fields.days(prefix + "retentionDays")
      maximum <- fields.optionalSize(prefix + "maximumSize")
    yield Profile(
      id = id,
      rules = fields.list(prefix + "rules"),
      categories = fields.list(prefix + "categories"),
      excludedRules = fields.list(prefix + "excludedRules"),
      retentionDays = days,
      maximumSize = maximum
    )

  private def readExclusion(fields: Fields, id: String): Result[Exclusion] =
    val prefix = s"exclusion.$id."
    for
      kind <- fields.required(prefix + "kind")
      rawValue <- fields.required(prefix + "value")
      value <-
        if kind == "tree" || kind == "path" then
          resolvePath(rawValue).map(path => path.toString)
        else Right(rawValue)
    yield Exclusion(
      id = id,
      kind = kind,
      value = value,
      scope = fields.optional(prefix + "scope")
    )

  private def parse(fields: Fields): Result[AppConfig] =
    val defaultProfile = fields.text("defaultProfile", "safe")
    for
      followLinks <- fields.bool("followSymbolicLinks", false)
      _ <- Result.check(!followLinks, AppError.BadConfig("Переход по ссылкам запрещён"))
      depth <- fields.integer("maximumScanDepth", 30)
      days <- fields.integer("defaultRetentionDays", 14)
      askExpired <- fields.bool("askAboutExpiredOnStartup", true)
      fullPaths <- fields.bool("logFullPaths", false)
      quarantine <- readPath(fields, "quarantineDirectory")
      state <- readPath(fields, "stateFile")
      log <- readPath(fields, "logFile")
      history <- readPath(fields, "historyFile")
      report <- readPath(fields, "reportFile")
      roots <- Result.collect(fields.list("roots")) { id =>
        readRoot(fields, id, depth, defaultProfile)
      }
      rules <- Result.collect(fields.list("rules"))(id => readRule(fields, id))
      profiles <- Result.collect(fields.list("profiles"))(id => readProfile(fields, id))
      exclusions <- Result.collect(fields.list("exclusions"))(id => readExclusion(fields, id))
    yield AppConfig(
      file = file,
      quarantine = quarantine,
      stateFile = state,
      logFile = log,
      historyFile = history,
      reportFile = report,
      defaultProfile = defaultProfile,
      defaultRetentionDays = days,
      maximumDepth = depth,
      askExpired = askExpired,
      logFullPaths = fullPaths,
      roots = roots,
      rules = rules,
      profiles = profiles,
      exclusions = exclusions,
      globalExclusions = fields.list("globalExclusions")
    )

  private def writeRoots(properties: Properties, roots: List[SearchRoot]): Unit =
    val ids = roots.map(root => root.id)
    properties.setProperty("roots", ids.mkString(";"))
    for root <- roots do
      val prefix = s"root.${root.id}."
      val portablePath = root.path.toString.replace('\\', '/')
      properties.setProperty(prefix + "name", root.name)
      properties.setProperty(prefix + "path", portablePath)
      properties.setProperty(prefix + "profile", root.profile)
      properties.setProperty(prefix + "depth", root.depth.toString)
      properties.setProperty(prefix + "enabled", root.enabled.toString)
      properties.setProperty(prefix + "exclusions", root.exclusions.mkString(";"))

  // Записываем файл только после разбора и проверки изменённых настроек.
  def saveRoots(roots: List[SearchRoot]): IOResult[AppConfig] =
    for
      properties <- readProperties()
      _ <- IOResult.attempt(writeRoots(properties, roots))
      config <- readConfig(properties)
      _ <- IOResult.attempt(PropertyFiles.save(file, properties))
    yield config
