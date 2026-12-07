package cleaner.ui

import cleaner.effect.{IO, IOResult}
import cleaner.model.*
import cleaner.search.{Scanner, ScanEvent}
import cleaner.quarantine.QuarantineService
import cleaner.storage.{HistoryService, ReportService}

class SearchMenu(config: AppConfig, history: HistoryService, quarantine: QuarantineService):
  private val view = new ResultView()
  private var lastScan: Option[ScanResult] = None
  private var selected: List[Candidate] = Nil

  private def candidates: List[Candidate] =
    lastScan match
      case Some(scan) => scan.candidates
      case None => Nil

  def report(): IOResult[Unit] =
    val service = new ReportService(config, history)
    for
      path <- service.save(lastScan, quarantine)
      _ <- IOResult.fromIO(Console.line("Отчёт: " + path))
    yield ()

  def profiles(): IO[Unit] =
    val lines = config.profiles.map { profile =>
      val categories = profile.categories.mkString(",")
      val rules = profile.rules.mkString(",")
      val excluded = profile.excludedRules.mkString(",")
      s"${profile.id} | категории=$categories | правила=$rules | исключены=$excluded"
    }
    Console.lines(lines)

  private def progress(event: ScanEvent): IO[Unit] = event match
    case ScanEvent.Started(path) => Console.line("Сканирование: " + path)
    case ScanEvent.Progress(count, found, bytes, path) =>
      Console.line(s"Проверено: $count; кандидатов: $found; байт: $bytes; каталог: $path")

  private def rootsFor(answer: String): Result[List[SearchRoot]] =
    if answer == "all" then Right(config.roots.filter(_.enabled))
    else
      val ids = Input.ids(answer)
      Result.collect(ids) { id =>
        config.roots.find(root => root.id == id).toRight(AppError.UnknownRoot(id))
      }

  private def showScan(found: ScanResult): IO[Unit] =
    for
      _ <- IO.delay {
        lastScan = Some(found)
        selected = Nil
      }
      _ <- view.show(found.candidates, Group.Category, Sort.Size, None)
      _ <- Console.lines(found.warnings)
      _ <- Console.line("Пропусков/ошибок: " + found.skipped.size)
    yield ()

  def scan(): IOResult[Unit] =
    for
      _ <- IOResult.fromIO(Console.lines(config.roots.map(r => s"${r.id} | ${r.path} | профиль=${r.profile}")))
      answer <- Input.ask("Точки через запятую или all для всех активных")
      roots <- IOResult.fromResult(rootsFor(answer))
      _ <- IOResult.fromResult(Result.check(roots.nonEmpty, AppError.NoRoots))
      profile <- Input.optional("Профиль или Enter для профиля точки")
      found <- new Scanner(config, history).scan(roots, profile, progress)
      _ <- IOResult.fromIO(showScan(found))
      _ <- report()
    yield ()

  def results(): IOResult[Unit] =
    for
      group <- Input.choice(
        "Группировка: root, category, rule",
        "root" -> Group.Root,
        "category" -> Group.Category,
        "rule" -> Group.Rule
      )
      sort <- Input.choice(
        "Сортировка: size, age, category, path",
        "size" -> Sort.Size,
        "age" -> Sort.Age,
        "category" -> Sort.Category,
        "path" -> Sort.Path
      )
      filter <- Input.optional("Фильтр: путь, категория или Enter")
      _ <- IOResult.fromIO(view.show(candidates, group, sort, filter))
    yield ()

  def details(): IOResult[Unit] =
    for
      id <- Input.integer("Номер объекта")
      item <- IOResult.fromResult {
        candidates.find(candidate => candidate.id == id).toRight(AppError.UnknownCandidate(id))
      }
      _ <- IOResult.fromIO(view.details(item))
    yield ()

  def select(): IOResult[Unit] =
    for
      choice <- Input.selection()
      items <- IOResult.fromResult(choice.select(candidates))
      _ <- IOResult.fromIO(IO.delay { selected = items })
      _ <- IOResult.fromIO(Console.line("Выбрано: " + items.size))
    yield ()

  private def retention(value: Option[String]): Result[Option[Int]] =
    value match
      case None => Right(None)
      case Some(text) =>
        for
          days <- Input.number(text)
          _ <- Result.check(days >= 0, AppError.InvalidDays)
        yield Some(days)

  private def moveSelected(days: Option[Int]): IOResult[Unit] =
    val move = for
      moved <- quarantine.quarantine(selected, days, candidates.size)
      _ <- Console.lines(moved.map {
        case (c, Right(e)) => s"Перемещён: ${c.relative}; номер: ${e.id}"
        case (c, Left(error)) => s"Пропущен ${c.relative}: ${error.message}"
      })
      _ <- IO.delay { selected = Nil }
    yield ()
    IOResult.fromIO(move).flatMap(_ => report())

  def move(): IOResult[Unit] =
    for
      _ <- IOResult.delay(Result.check(selected.nonEmpty, AppError.EmptySelection))
      _ <- IOResult.fromIO(view.show(selected, Group.Category, Sort.Path, None))
      value <- Input.optional("Срок в днях или Enter для срока правила")
      days <- IOResult.fromResult(retention(value))
      durations = selected.map { candidate =>
        val duration = days.getOrElse(candidate.retentionDays)
        s"${candidate.relative} — $duration дней"
      }
      _ <- IOResult.fromIO(Console.lines(durations))
      ok <- Input.confirm("Поместить эти объекты в карантин?")
      _ <- if ok then moveSelected(days) else IOResult.pure(())
    yield ()
