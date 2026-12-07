package cleaner.ui

import cleaner.config.ConfigService
import cleaner.effect.{IO, IOResult}
import cleaner.model.*
import cleaner.quarantine.{QuarantineService, StateService}
import cleaner.storage.HistoryService

class ConsoleMenu(files: ConfigService, initial: AppConfig, state: StateService):
  private var config = initial
  private var history = new HistoryService(config)
  private var quarantine = new QuarantineService(config, state, history)
  private var search = new SearchMenu(config, history, quarantine)
  private var entries = new QuarantineMenu(quarantine, files, history, () => search.report())

  private def applyConfig(next: AppConfig): IO[Unit] =
    for
      nextState <- StateService.open(next)
      _ <- flushErrors()
      _ <- IO.delay {
        val previousEvents = history.session.toList
        config = next
        history = new HistoryService(config)
        history.session ++= previousEvents
        quarantine = new QuarantineService(config, nextState, history)
        search = new SearchMenu(config, history, quarantine)
        entries = new QuarantineMenu(quarantine, files, history, () => search.report())
      }
    yield ()

  private def showRoots(): IO[Unit] =
    val lines = config.roots.map { root =>
      val exclusions = root.exclusions.mkString(",")
      s"${root.id} | ${root.name} | ${root.path} | ${root.profile} | " +
        s"глубина=${root.depth} | активна=${root.enabled} | исключения=$exclusions"
    }
    Console.lines(lines)

  private def editRoot(edit: Boolean): IOResult[Unit] =
    val save = for
      _ <- IOResult.fromIO(showRoots())
      id <- Input.ask("Идентификатор точки")
      exists = config.roots.exists(_.id == id)
      _ <- IOResult.fromResult(
        if edit then Result.check(exists, AppError.UnknownRoot(id))
        else Result.check(!exists, AppError.DuplicateRoot(id))
      )
      name <- Input.ask("Название")
      path <- Input.ask("Путь").flatMap(files.userPath)
      profile <- Input.ask("Профиль")
      depth <- Input.integer("Глубина")
      enabledText <- Input.ask("Активна? true/false")
      enabled <- IOResult.fromResult {
        enabledText.toBooleanOption.toRight(AppError.BadBoolean(enabledText))
      }
      exclusions <- Input.ask("Исключения через запятую или Enter")
      root = SearchRoot(
        id = id,
        name = name,
        path = path,
        profile = profile,
        depth = depth,
        enabled = enabled,
        exclusions = Input.ids(exclusions)
      )
      otherRoots = config.roots.filterNot(item => item.id == id)
      next <- files.saveRoots(otherRoots :+ root)
    yield (id, next)
    save.thenIO { case (id, next) =>
      val action = if edit then "ROOT_EDIT" else "ROOT_ADD"
      for
        _ <- applyConfig(next)
        _ <- history.recordIO(action, id)
      yield ()
    }

  private def removeRoot(): IOResult[Unit] =
    val save = for
      _ <- IOResult.fromIO(showRoots())
      id <- Input.ask("Идентификатор точки")
      _ <- IOResult.fromResult(Result.check(config.roots.exists(_.id == id), AppError.UnknownRoot(id)))
      next <- files.saveRoots(config.roots.filterNot(_.id == id))
    yield (id, next)
    save.thenIO { case (id, next) =>
      applyConfig(next).flatMap(_ => history.recordIO("ROOT_REMOVE", id))
    }

  private def reload(): IOResult[Unit] =
    files.load().flatMap { next =>
      val samePaths = next.quarantine == config.quarantine && next.stateFile == config.stateFile
      IOResult.fromResult(Result.check(samePaths, AppError.RestartRequired)).thenIO { _ =>
        applyConfig(next).flatMap(_ => history.recordIO("RELOAD", "Настройки загружены; результаты сброшены"))
      }
    }

  private def showHistory(): IOResult[Unit] = history.readRows().thenIO { rows =>
    if rows.isEmpty then Console.line("История пока пуста.")
    else Console.lines(rows.map(row =>
      if row.size == 5 then row.mkString(" | ") else "Повреждённая строка истории."))
  }

  private def execute(command: Command): IOResult[Unit] = command match
    case Command.ShowRoots => IOResult.fromIO(showRoots())
    case Command.AddRoot => editRoot(false)
    case Command.EditRoot => editRoot(true)
    case Command.RemoveRoot => removeRoot()
    case Command.Profiles => IOResult.fromIO(search.profiles())
    case Command.Scan => search.scan()
    case Command.Results => search.results()
    case Command.Details => search.details()
    case Command.Select => search.select()
    case Command.Move => search.move()
    case Command.ShowEntries => entries.show()
    case Command.Restore => entries.restore()
    case Command.Extend => entries.extend()
    case Command.Purge => entries.purgeSelected()
    case Command.Expired => entries.expired()
    case Command.History => showHistory()
    case Command.Report => search.report()
    case Command.Reload => reload()

  private def choose[A](
    title: String,
    items: List[A],
    label: A => String,
    back: String
  ): IO[Result[Option[A]]] =
    val options = items.zipWithIndex.map { case (item, index) =>
      s"${index + 1}. ${label(item)}"
    }
    val lines = List("\n" + title) ++ options ++ List("0. " + back)
    for
      _ <- Console.lines(lines)
      answer <- Input.integer("Введите номер").io
    yield
      answer match
        case Left(AppError.EndOfInput) => Left(AppError.EndOfInput)
        case Left(error) => Left(AppError.InvalidMenuChoice(error.message))
        case Right(0) => Right(None)
        case Right(number) =>
          items.lift(number - 1) match
            case Some(item) => Right(Some(item))
            case None =>
              val error = AppError.UnknownCommand(number.toString)
              Left(AppError.InvalidMenuChoice(error.message))

  private def flushErrors(): IO[Unit] =
    for
      errors <- IO.delay(history.takeErrors())
      _ <- Console.lines(errors.map(error => error.message))
    yield ()

  // false означает, что поток ввода закрыт и меню должно завершиться.
  private def handle(result: Result[Unit]): IO[Boolean] =
    val response = result match
      case Left(AppError.EndOfInput) => IO.pure(false)
      case Left(AppError.InvalidMenuChoice(reason)) =>
        for
          _ <- Console.line(reason)
          _ <- history.recordIO("UNKNOWN_COMMAND", "Неверный номер пункта")
        yield true
      case Left(error) =>
        for
          _ <- Console.line("Операция не выполнена: " + error.message)
          _ <- history.recordIO("ERROR", history.errorDetails(error), "ERROR")
        yield true
      case Right(_) => IO.pure(true)
    for
      running <- response
      _ <- flushErrors()
    yield running

  private def mainMenu(): IO[Unit] =
    val sections = Section.values.toList
    choose("Менеджер временных файлов", sections, (section: Section) => section.title, "Выход").flatMap {
      case Right(None) => IO.pure(())
      case Right(Some(section)) => sectionMenu(section)
      case Left(error) =>
        handle(Left(error)).flatMap { running =>
          if running then mainMenu() else IO.pure(())
        }
    }

  private def sectionMenu(section: Section): IO[Unit] =
    val commands = Command.values.toList.filter(command => command.section == section)
    def continue(result: Result[Unit]): IO[Unit] =
      handle(result).flatMap { running =>
        if running then sectionMenu(section) else IO.pure(())
      }

    choose(section.title, commands, (command: Command) => command.title, "Назад").flatMap {
      case Right(None) => mainMenu()
      case Right(Some(command)) => execute(command).io.flatMap(continue)
      case Left(error) => continue(Left(error))
    }

  private def checkExpiration(): IOResult[Unit] =
    if !config.askExpired then IOResult.pure(())
    else
      quarantine.expired.flatMap { items =>
        if items.isEmpty then IOResult.pure(())
        else entries.expired()
      }

  private def startup(): IOResult[Unit] =
    for
      _ <- entries.show()
      _ <- checkExpiration()
    yield ()

  def run(): IO[Unit] =
    for
      _ <- history.recordIO("START", "Программа запущена")
      initialResult <- startup().io
      running <- handle(initialResult)
      _ <- if running then mainMenu() else IO.pure(())
      _ <- history.recordIO("EXIT", "Программа завершена")
      _ <- flushErrors()
    yield ()
