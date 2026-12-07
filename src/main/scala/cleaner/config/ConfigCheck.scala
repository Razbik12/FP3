package cleaner.config

import cleaner.effect.IOResult
import cleaner.model.*
import cleaner.storage.FileService
import java.nio.file.{FileSystems, Files, Paths}
import java.util.regex.Pattern

object ConfigCheck:
  private def check(condition: Boolean, reason: String): Result[Unit] =
    Result.check(condition, AppError.BadConfig(reason))

  // вызывается при проверке настроек, пробуем создать проверку по маске
  // если маска написана неправильно, будет ошибка
  private def mask(value: String): Result[Unit] =
    val glob = "glob:" + value
    val matcher = Result.attempt(FileSystems.getDefault.getPathMatcher(glob))
    matcher match
      case Right(_) => Right(())
      case Left(_) => Left(AppError.BadConfig(s"Неверная маска: $value"))

  // проверяем что настройки подходят для работы программы
  def validate(config: AppConfig): IOResult[Unit] =
    IOResult.delay {
      validateSettings(config)
    }

  private def validateSettings(config: AppConfig): Result[Unit] =
    // собираем существующие названия и id для следующих проверок
    val rules = config.rules.map(_.id)
    val categories = config.rules.map(_.category)
    val exclusions = config.exclusions.map(_.id)
    // настройки, история и остальные служебные файлы должны иметь разные пути
    val files = List(config.file, config.stateFile, config.logFile, config.historyFile, config.reportFile)
    val homeSetting = System.getProperty("user.home")
    val home = Paths.get(homeSetting).toAbsolutePath.normalize()

    // проверяем каждую точку: доступ, профиль, исключения и расположение карантина
    def checkRoot(r: SearchRoot): Result[Unit] =
      val insideTechnicalDirectory = config.technicalPaths.exists { path =>
        r.path.startsWith(path)
      }
      val containsQuarantine = r.enabled && config.quarantine.startsWith(r.path)
      for
        _ <- check(r.depth >= 0, s"Отрицательная глубина: ${r.id}")
        _ <- config.profile(r.profile)
        _ <- FileService.checkNoLinks(r.path)
        _ <- check(Files.isDirectory(r.path) && Files.isReadable(r.path), s"Точка недоступна: ${r.path}")
        // пробуем открыть папку, сразу закрываем, здесь её файлы ещё не ищем
        _ <- Result.attempt(Files.newDirectoryStream(r.path).close())
        _ <- check(!insideTechnicalDirectory, "Точка в служебном каталоге")
        _ <- check(!containsQuarantine, "Карантин внутри точки поиска")
        _ <- check(r.exclusions.forall(exclusions.contains), "Неизвестное исключение точки")
      yield ()

    // у правил проверяем тип объекта, размеры, сроки и правильность масок
    def checkRule(r: Rule): Result[Unit] =
      val knownTypes = Set("file", "directory", "any")
      val maximumIsValid = r.maximumSize.forall(maximum => maximum >= r.minimumSize)
      val validLimits = r.minimumAgeHours >= 0 && r.minimumSize >= 0 && maximumIsValid
      val masks = r.patterns ++ r.parentContains ++ r.contains ++ r.relativePattern.toList
      for
        _ <- check(knownTypes.contains(r.targetType), s"Неверный тип: ${r.id}")
        _ <- check(validLimits, s"Неверные ограничения: ${r.id}")
        _ <- Result.collect(masks)(mask)
        // пробуем собрать регулярное выражение, если оно кривое будет ошибка
        _ <- Result.collect(r.regex.toList)(v => Result.attempt(Pattern.compile(v)).left.map(_ => AppError.BadConfig(v)))
      yield ()

    // профиль не должен ссылаться на несуществующие правила или категории
    def checkProfile(p: Profile): Result[Unit] =
      for
        _ <- check((p.rules ++ p.excludedRules).forall(rules.contains), s"Неизвестное правило: ${p.id}")
        _ <- check(p.categories.forall(categories.contains), s"Неизвестная категория: ${p.id}")
        _ <- check(p.maximumSize.forall(_ >= 0), s"Отрицательный размер: ${p.id}")
      yield ()

    // исключение тоже проверяем, чтобы не было непонятного типа или пустого значения
    def checkExclusion(e: Exclusion): Result[Unit] =
      val valid = e.kind match
        case "category" => categories.contains(e.value)
        case "rule" => rules.contains(e.value)
        case "youngerHours" => e.value.toLongOption.exists(_ >= 0)
        case "path" | "tree" | "name" | "mask" | "extension" => true
        case _ => false
      for
        _ <- check(valid, s"Неверное исключение: ${e.id}")
        _ <- Result.collect(e.scope.toList)(mask)
        _ <- if e.kind == "mask" then mask(e.value) else Right(())
      yield ()

    val rootIds = config.roots.map(root => root.id)
    val profileIds = config.profiles.map(profile => profile.id)
    val idGroups = List(rootIds, rules, profileIds, exclusions)

    for
      // Идентификаторы должны быть уникальны внутри каждого списка.
      _ <- Result.collect(idGroups) { ids =>
        val unique = ids == ids.distinct
        val valid = ids.forall(id => id.matches("[A-Za-z0-9_-]+"))
        check(unique && valid, "Повтор или неверный ID")
      }
      // отрицательная глубина и отрицательный срок нам не подходят
      _ <- check(config.maximumDepth >= 0 && config.defaultRetentionDays >= 0, "Отрицательная глубина или срок")
      // этот вызов выдаст ошибку, если профиля по умолчанию нет
      _ <- config.profile(config.defaultProfile)
      // нельзя сделать весь диск или домашнюю папку карантином
      _ <- check(config.quarantine != config.quarantine.getRoot && config.quarantine != home, "Недопустимый каталог карантина")
      _ <- FileService.checkNoLinks(config.quarantine)
      // карантин должен существовать и быть доступным для записи
      _ <- check(Files.isDirectory(config.quarantine) && Files.isWritable(config.quarantine), "Каталог карантина недоступен")
      _ <- check(files.distinct == files && !files.exists(_.startsWith(config.quarantine)), "Проверьте служебные пути")
      _ <- Result.collect(files)(FileService.checkNoLinks)
      _ <- check(config.globalExclusions.forall(exclusions.contains), "Неизвестное общее исключение")
      _ <- Result.collect(config.roots)(checkRoot)
      _ <- Result.collect(config.rules)(checkRule)
      _ <- Result.collect(config.profiles)(checkProfile)
      _ <- Result.collect(config.exclusions)(checkExclusion)
    yield ()
