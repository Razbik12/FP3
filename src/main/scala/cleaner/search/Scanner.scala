package cleaner.search

import cleaner.config.ConfigCheck
import cleaner.effect.{IO, IOResult}
import cleaner.model.*
import cleaner.storage.{FileService, HistoryService}
import java.nio.file.{Files, LinkOption, Path}
import scala.collection.mutable.ListBuffer

// Сканер сообщает о ходе поиска. Меню решает, как показать события.
enum ScanEvent:
  case Started(root: Path)
  case Progress(checked: Long, found: Int, bytes: Long, folder: Path)

class Scanner(config: AppConfig, history: HistoryService):
  private val matcher = new RuleMatcher(config)

  private def orderedRules(
    rules: List[Rule],
    path: Path,
    root: SearchRoot,
    info: FileInfo
  ): Result[List[Rule]] =
    val checked = Result.collect(rules) { rule =>
      for
        fits <- matcher.matches(rule, path, root, info)
        skip <- matcher.excluded(path, root, Some(rule))
      yield Option.when(fits && !skip)(rule)
    }

    checked.map { results =>
      results.flatten.sortBy { rule =>
        val position = config.rules.indexOf(rule)
        // Минус задаёт порядок от большего приоритета к меньшему.
        (-rule.priority.toLong, -rule.specificity, position)
      }
    }

  private def candidate(path: Path, root: SearchRoot, profile: Profile): Result[Option[Candidate]] =
    val rules = config.rulesFor(profile).filter { rule =>
      matcher.possible(rule, path, root)
    }
    if rules.isEmpty || matcher.protectedPath(path) then Right(None)
    else
      for
        info <- FileService.info(path)
        ordered <- orderedRules(rules, path, root, info)
        item <- chooseCandidate(path, root, profile, info, ordered)
      yield item

  private def chooseCandidate(
    path: Path,
    root: SearchRoot,
    profile: Profile,
    info: FileInfo,
    ordered: List[Rule]
  ): Result[Option[Candidate]] =
    if !profile.maximumSize.forall(maximum => info.size <= maximum) then Right(None)
    else
      ordered match
        case Nil => Right(None)
        case rule :: alternatives =>
          matcher.checkSafe(path, root, rule).map { _ =>
            val configuredDays = profile.retentionDays.orElse(rule.retentionDays)
            val days = configuredDays.getOrElse(config.defaultRetentionDays)
            val item = Candidate(
              id = 0,
              path = path,
              root = root,
              profile = profile.id,
              relative = root.path.relativize(path).toString,
              info = info,
              rule = rule,
              otherRules = alternatives.map(other => other.id),
              retentionDays = days,
              reason = matcher.reason(rule),
              warnings = List("Проверьте объект перед перемещением в карантин.")
            )
            Some(item)
          }

  def scan(
    roots: List[SearchRoot],
    overrideProfile: Option[String],
    notify: ScanEvent => IO[Unit]
  ): IOResult[ScanResult] =
    val rootNames = roots.map(root => root.id).mkString(",")
    val profileNames = roots.map(root => overrideProfile.getOrElse(root.profile)).mkString(",")
    val details = s"roots=$rootNames; profiles=$profileNames"
    for
      _ <- ConfigCheck.validate(config)
      _ <- IOResult.fromIO(history.recordIO("SCAN_START", details))
      pairs <- IOResult.fromResult {
        Result.collect(roots) { root =>
          val id = overrideProfile.getOrElse(root.profile)
          config.profile(id).map(profile => (root, profile))
        }
      }
      result <- IOResult.fromIO(walk(pairs, notify))
    yield result

  private def overlapWarnings(roots: List[SearchRoot]): List[String] =
    for
      a <- roots
      b <- roots
      if a.id < b.id && (a.path.startsWith(b.path) || b.path.startsWith(a.path))
    yield s"Пересекаются точки ${a.id} и ${b.id}. Повторы будут убраны."

  private def uniqueCandidates(found: List[Candidate]): List[Candidate] =
    val shallowFirst = found.sortBy(item => item.path.getNameCount)
    val kept = ListBuffer.empty[Candidate]
    for item <- shallowFirst do
      val alreadyCovered = kept.exists(previous => item.path.startsWith(previous.path))
      if !alreadyCovered then kept += item

    kept.toList.zipWithIndex.map { case (item, index) =>
      item.copy(id = index + 1)
    }

  private def walk(pairs: List[(SearchRoot, Profile)], notify: ScanEvent => IO[Unit]): IO[ScanResult] =
    val found = ListBuffer.empty[Candidate]
    val skips = ListBuffer.empty[Skipped]
    var checked = 0L

    def failed(path: Path, root: SearchRoot, error: AppError): Unit =
      skips += Skipped(path, SkipReason.Failed(error))
      error match
        case AppError.Excluded(_) | AppError.Protected(_) => ()
        case _ => history.record("SCAN_ERROR", s"${root.id}; ${history.errorDetails(error)}", "ERROR")

    def readChildren(path: Path, root: SearchRoot): List[Path] =
      FileService.children(path) match
        case Right(children) => children
        case Left(error) =>
          failed(path, root, error)
          Nil

    def visitChildren(path: Path, root: SearchRoot, depth: Int): List[Path] =
      if !Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS) then Nil
      else if depth >= math.min(root.depth, config.maximumDepth) then
        skips += Skipped(path, SkipReason.DepthLimit)
        Nil
      else readChildren(path, root)

    // Проверяем один объект и возвращаем его детей, если нужно идти глубже.
    def inspect(path: Path, root: SearchRoot, profile: Profile, depth: Int): IO[List[Path]] = IO.delay {
      val allowed = for
        _ <- FileService.checkNoLinks(path)
        _ <- Result.check(!config.technicalPaths.exists(path.startsWith(_)), AppError.Protected(path.toString))
        skip <- matcher.excluded(path, root)
        _ <- Result.check(!skip, AppError.Excluded(path.toString))
      yield ()
      allowed match
        case Left(error) =>
          failed(path, root, error)
          Nil
        case Right(_) =>
          candidate(path, root, profile) match
            case Right(Some(item)) =>
              found += item
              history.record("CANDIDATE", history.path(item) + "; rule=" + item.rule.id)
              Nil
            case Right(None) =>
              visitChildren(path, root, depth)
            case Left(error) =>
              failed(path, root, error)
              visitChildren(path, root, depth)
    }

    def beforeVisit(): IO[Boolean] = IO.delay {
      val running = !Thread.currentThread().isInterrupted
      if running then checked += 1
      running
    }

    def visit(path: Path, root: SearchRoot, profile: Profile, depth: Int): IO[Unit] =
      beforeVisit().flatMap { running =>
        if !running then IO.pure(())
        else
          val progress =
            if checked % 100 == 0 then
              val bytes = found.map(item => item.info.size).sum
              val event = ScanEvent.Progress(checked, found.size, bytes, path.getParent)
              notify(event)
            else IO.pure(())
          for
            _ <- progress
            children <- inspect(path, root, profile, depth)
            _ <- IO.foreach(children)(child => visit(child, root, profile, depth + 1))
          yield ()
      }

    def startRoot(root: SearchRoot): IO[List[Path]] = IO.delay {
      if math.min(root.depth, config.maximumDepth) == 0 then
        skips += Skipped(root.path, SkipReason.DepthLimit)
        Nil
      else FileService.checkNoLinks(root.path) match
        case Left(error) =>
          failed(root.path, root, error)
          Nil
        case Right(_) => readChildren(root.path, root)
    }

    def scanRoot(root: SearchRoot, profile: Profile): IO[Unit] =
      IO.delay(Thread.currentThread().isInterrupted).flatMap { interrupted =>
        if interrupted then IO.pure(())
        else
          for
            _ <- notify(ScanEvent.Started(root.path))
            children <- startRoot(root)
            _ <- IO.foreach(children)(child => visit(child, root, profile, 1))
          yield ()
      }

    for
      _ <- IO.foreach(pairs) { case (root, profile) => scanRoot(root, profile) }
      result <- IO.delay {
        val roots = pairs.map(_._1)
        val items = uniqueCandidates(found.toList)
        val warnings = overlapWarnings(roots) ++
          Option.when(Thread.currentThread().isInterrupted)("Поиск прерван. Показан неполный результат.")
        history.record("SCAN_END", s"checked=$checked; found=${items.size}; errorsOrSkipped=${skips.size}")
        ScanResult(items, checked, roots.map(_.id), pairs.map(_._2.id), skips.toList, warnings)
      }
    yield result
