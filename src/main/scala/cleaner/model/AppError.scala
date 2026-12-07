package cleaner.model

import scala.util.control.NonFatal

// Right хранит результат операции, Left хранит причину ошибки.
type Result[A] = Either[AppError, A]

// Меню показывает сообщение из соответствующего варианта ошибки.
enum AppError(val message: String):
  case EndOfInput extends AppError("Ввод завершён")
  case InvalidMenuChoice(reason: String) extends AppError(reason)
  case UnknownCommand(value: String) extends AppError(s"Нет такой команды: $value")
  case BadNumber(value: String) extends AppError(s"Нужно целое число: $value")
  case BadBoolean(value: String) extends AppError(s"Нужно true или false: $value")
  case BadPath(value: String) extends AppError(s"Неверный путь: $value")
  case BadConfig(reason: String) extends AppError(s"Ошибка настроек: $reason")
  case DamagedState(reason: String) extends AppError(s"Состояние повреждено: $reason. Карантин заблокирован.")
  case UnknownProfile(id: String) extends AppError(s"Неизвестный профиль: $id")
  case UnknownRoot(id: String) extends AppError(s"Точка не найдена: $id")
  case DuplicateRoot(id: String) extends AppError(s"Идентификатор точки занят: $id")
  case UnknownCandidate(id: Int) extends AppError(s"Нет объекта с номером $id")
  case UnknownEntry(id: String) extends AppError(s"Нет записи карантина: $id")
  case EmptySelection extends AppError("Сначала выберите объекты")
  case NoRoots extends AppError("Точки не выбраны")
  case InvalidDays extends AppError("Недопустимый срок хранения")
  case NotActive(id: String) extends AppError(s"Операция с записью $id не завершена")
  case NotExpired(id: String) extends AppError(s"Срок записи $id ещё не истёк")
  case Occupied(path: String) extends AppError(s"Путь уже занят: $path")
  case Protected(path: String) extends AppError(s"Защищённый путь: $path")
  case Excluded(path: String) extends AppError(s"Объект исключён: $path")
  case UnsafeFile(path: String) extends AppError(s"Ссылка или специальный файл: $path")
  case NoAccess(path: String) extends AppError(s"Нет доступа: $path")
  case NoSpace(path: String) extends AppError(s"Недостаточно места: $path")
  case DifferentDisk extends AppError("Карантин и исходный файл должны быть на одном диске")
  case FileChanged(path: String) extends AppError(s"Объект изменился: $path")
  case RuleChanged(path: String) extends AppError(s"Правило больше не подходит: $path")
  case RestartRequired extends AppError("Для изменения пути карантина или состояния перезапустите программу")
  case AlreadyRunning extends AppError("Программа уже работает с этим состоянием")
  case Interrupted extends AppError("Операция прервана")
  case FileError(reason: String) extends AppError(s"Ошибка файловой системы: $reason")

object Result:
  def check(condition: Boolean, error: => AppError): Result[Unit] =
    if condition then Right(())
    else Left(error)

  def attempt[A](action: => A): Result[A] =
    try
      Right(action)
    catch
      case NonFatal(error) => Left(fileError(error))

  def fileError(error: Throwable): AppError =
    val fallback = error.getClass.getSimpleName
    val message = Option(error.getMessage).getOrElse(fallback)
    AppError.FileError(message)

  // Возвращаем результаты в исходном порядке и прекращаем работу на первой ошибке.
  def collect[A, B](items: List[A])(run: A => Result[B]): Result[List[B]] =
    @scala.annotation.tailrec
    def readNext(remaining: List[A], completed: List[B]): Result[List[B]] =
      remaining match
        case Nil => Right(completed.reverse)
        case item :: rest =>
          run(item) match
            case Left(error) => Left(error)
            case Right(value) => readNext(rest, value :: completed)

    readNext(items, Nil)
