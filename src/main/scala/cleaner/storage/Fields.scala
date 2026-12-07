package cleaner.storage

import cleaner.model.*
import java.util.Properties

// Превращает строки в числа, списки и другие значения настроек.
class Fields(properties: Properties):
  def optional(key: String): Option[String] =
    val raw = Option(properties.getProperty(key))
    val trimmed = raw.map(value => value.trim)
    trimmed.filter(value => value.nonEmpty)

  def text(key: String, default: String): String =
    optional(key).getOrElse(default)

  def list(key: String): List[String] =
    optional(key) match
      case None => Nil
      case Some(value) =>
        val parts = value.split(";").toList
        parts.map(part => part.trim).filter(part => part.nonEmpty)

  def required(key: String): Result[String] =
    optional(key).toRight(AppError.BadConfig(s"Нет поля $key"))

  def integer(key: String, default: Int): Result[Int] =
    val value = text(key, default.toString)
    value.toIntOption.toRight(AppError.BadConfig(s"Нужно целое число в $key"))

  def number(key: String, default: Long): Result[Long] =
    val value = text(key, default.toString)
    value.toLongOption.toRight(AppError.BadConfig(s"Нужно число в $key"))

  def optionalSize(key: String): Result[Option[Long]] =
    optional(key) match
      case None => Right(None)
      case Some(value) =>
        value.toLongOption match
          case Some(size) if size >= 0 => Right(Some(size))
          case _ => Left(AppError.BadConfig(key))

  def bool(key: String, default: Boolean): Result[Boolean] =
    val value = text(key, default.toString)
    value.toBooleanOption.toRight(AppError.BadConfig(s"Нужно true или false в $key"))

  def days(key: String): Result[Option[Int]] =
    optional(key) match
      case None => Right(None)
      case Some(value) =>
        value.toIntOption match
          case Some(days) if days >= 0 => Right(Some(days))
          case _ => Left(AppError.BadConfig(key))
