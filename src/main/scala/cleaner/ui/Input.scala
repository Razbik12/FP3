package cleaner.ui

import cleaner.effect.IOResult
import cleaner.model.*
import scala.io.StdIn

object Input:
  def ask(question: String): IOResult[String] =
    IOResult.delay {
      print(question + ": ")
      val answer = Option(StdIn.readLine())
      answer.map(line => line.trim).toRight(AppError.EndOfInput)
    }

  def optional(question: String): IOResult[Option[String]] =
    ask(question).map { answer =>
      if answer.isEmpty then None else Some(answer)
    }

  def number(text: String): Result[Int] =
    text.toIntOption.toRight(AppError.BadNumber(text))

  def integer(question: String): IOResult[Int] =
    for
      answer <- ask(question)
      value <- IOResult.fromResult(number(answer))
    yield value

  def ids(text: String): List[String] =
    val parts = text.split(",").toList
    val trimmed = parts.map(part => part.trim)
    trimmed.filter(part => part.nonEmpty).distinct

  def confirm(question: String): IOResult[Boolean] =
    ask(question + " Напишите ДА").map(answer => answer == "ДА")

  def choice[A](question: String, options: (String, A)*): IOResult[A] =
    for
      answer <- ask(question)
      value <- IOResult.fromResult {
        options.toMap.get(answer).toRight(AppError.UnknownCommand(answer))
      }
    yield value

  private def numberedSelection(): IOResult[Selection] =
    for
      answer <- ask("Номера через запятую")
      values <- IOResult.fromResult(Result.collect(ids(answer))(number))
    yield Selection.Ids(values)

  def selection(): IOResult[Selection] =
    val prompt = "Выбор: ids, category, rule, all, clear"
    ask(prompt).flatMap {
      case "ids" => numberedSelection()
      case "category" => ask("Категория").map(name => Selection.Category(name))
      case "rule" => ask("Правило").map(id => Selection.Rule(id))
      case "all" => IOResult.pure(Selection.All)
      case "clear" => IOResult.pure(Selection.Clear)
      case answer => IOResult.fail(AppError.UnknownCommand(answer))
    }
