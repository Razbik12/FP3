package cleaner.search

import cleaner.model.*
import cleaner.storage.FileService
import java.nio.file.{Files, LinkOption, Path, Paths}

private[cleaner] class RuleMatcher(config: AppConfig):
  private val millisecondsPerHour = 3600000L

  // Быстрая проверка перед расчётом размера и отпечатка объекта.
  def possible(rule: Rule, path: Path, root: SearchRoot): Boolean =
    val name = path.getFileName.toString
    val isDirectory = Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS)
    val correctType = rule.targetType match
      case "any" => true
      case "directory" => isDirectory
      case _ => !isDirectory

    if !correctType then false
    else if !rule.exactName.forall(exact => exact == name) then false
    else if rule.patterns.nonEmpty && !rule.patterns.exists(mask => FileService.matches(mask, name)) then false
    else if !rule.regex.forall(pattern => name.matches(pattern)) then false
    else if !rule.extension.forall(extension => name.endsWith(extension)) then false
    else
      rule.relativePattern.forall { pattern =>
        val relative = root.path.relativize(path).toString
        FileService.matches(pattern, relative)
      }

  private def containsAny(folder: Path, masks: List[String]): Result[Boolean] =
    if masks.isEmpty then Right(true)
    else if !Files.isDirectory(folder) then Right(false)
    else FileService.children(folder).map { entries =>
      entries.exists { entry =>
        val file = Files.isRegularFile(entry, LinkOption.NOFOLLOW_LINKS)
        file && masks.exists(mask => FileService.matches(mask, entry.getFileName.toString))
      }
    }

  private def ageHours(modified: Long): Long =
    val elapsed = System.currentTimeMillis() - modified
    elapsed / millisecondsPerHour

  def matches(rule: Rule, path: Path, root: SearchRoot, info: FileInfo): Result[Boolean] =
    val age = ageHours(info.modified)
    val sizeAllowed = info.size >= rule.minimumSize &&
      rule.maximumSize.forall(maximum => info.size <= maximum)

    if !possible(rule, path, root) || age < rule.minimumAgeHours || !sizeAllowed then
      Right(false)
    else
      for
        parentMatches <- containsAny(path.getParent, rule.parentContains)
        contentsMatch <- containsAny(path, rule.contains)
      yield parentMatches && contentsMatch

  def reason(rule: Rule): String =
    val parts = List(
      rule.description,
      rule.exactName.map(name => "имя = " + name),
      Option.when(rule.patterns.nonEmpty)("маска: " + rule.patterns.mkString(", ")),
      rule.regex.map(pattern => "выражение: " + pattern),
      rule.extension.map(extension => "расширение: " + extension),
      rule.relativePattern.map(pattern => "путь: " + pattern),
      Option.when(rule.parentContains.nonEmpty)("рядом есть " + rule.parentContains.mkString(" или ")),
      Option.when(rule.contains.nonEmpty)("внутри есть " + rule.contains.mkString(" или ")),
      Some(s"возраст от ${rule.minimumAgeHours} ч."),
      Some(s"размер от ${rule.minimumSize} байт"),
      rule.maximumSize.map(size => s"размер до $size байт")
    )
    parts.flatten.filter(part => part.nonEmpty).mkString("; ")

  def protectedPath(path: Path): Boolean =
    val home = Paths.get(System.getProperty("user.home")).toAbsolutePath.normalize()
    val searchRoot = config.roots.exists(root => root.path == path)
    val touchesServicePath = config.technicalPaths.exists { servicePath =>
      path.startsWith(servicePath) || servicePath.startsWith(path)
    }
    path == path.getRoot || path == home || searchRoot || touchesServicePath

  private def applies(
    exclusion: Exclusion,
    path: Path,
    root: SearchRoot,
    rule: Option[Rule]
  ): Boolean =
    val relative = root.path.relativize(path).toString
    val inScope = exclusion.scope.forall(mask => FileService.matches(mask, relative))
    if !inScope then false
    else
      val name = Option(path.getFileName).map(part => part.toString)
      val value = exclusion.value
      exclusion.kind match
        case "path" => path == Paths.get(value)
        case "tree" => path.startsWith(Paths.get(value))
        case "name" => name.contains(value)
        case "mask" =>
          FileService.matches(value, relative) ||
            name.exists(fileName => FileService.matches(value, fileName))
        case "extension" => name.exists(fileName => fileName.endsWith(value))
        case "category" => rule.exists(item => item.category == value)
        case "rule" => rule.exists(item => item.id == value)
        case "youngerHours" =>
          val modified = Files.getLastModifiedTime(path).toMillis
          ageHours(modified) < value.toLong
        case _ => false

  def excluded(path: Path, root: SearchRoot, rule: Option[Rule] = None): Result[Boolean] =
    Result.attempt {
      val ids = config.globalExclusions ++ root.exclusions
      val exclusions = config.exclusions.filter(item => ids.contains(item.id))
      val inheritedKinds = Set("path", "tree", "name", "mask")

      exclusions.exists { exclusion =>
        // Исключённая папка защищает и вложенные объекты.
        val paths =
          if inheritedKinds.contains(exclusion.kind) then FileService.pathAndParents(path)
          else List(path)
        paths.exists(entry => applies(exclusion, entry, root, rule))
      }
    }

  private def checkExclusion(path: Path, root: SearchRoot, rule: Rule): Result[Unit] =
    for
      skip <- excluded(path, root, Some(rule))
      _ <- Result.check(!skip, AppError.Excluded(path.toString))
    yield ()

  private def checkItem(path: Path, root: SearchRoot, rule: Rule): Result[Unit] =
    for
      _ <- Result.check(!protectedPath(path), AppError.Protected(path.toString))
      _ <- checkExclusion(path, root, rule)
      _ <- Result.check(Files.isReadable(path), AppError.NoAccess(path.toString))
      info <- FileService.info(path)
      _ <- Result.collect(config.rules.filter(item => item.enabled)) { otherRule =>
        matches(otherRule, path, root, info).flatMap { fits =>
          if fits then checkExclusion(path, root, otherRule)
          else Right(())
        }
      }
    yield ()

  def checkSafe(path: Path, root: SearchRoot, rule: Rule): Result[Unit] =
    val insideRoot = path.startsWith(root.path) && path != root.path
    for
      _ <- Result.check(insideRoot, AppError.Protected(path.toString))
      _ <- FileService.checkNoLinks(root.path)
      tree <- FileService.tree(path)
      _ <- Result.collect(tree)(entry => checkItem(entry, root, rule))
    yield ()
