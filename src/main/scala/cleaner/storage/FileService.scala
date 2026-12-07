package cleaner.storage

import cleaner.model.*
import java.nio.file.*
import java.nio.file.attribute.BasicFileAttributes
import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import scala.jdk.CollectionConverters.*

// Общие операции с диском. Сервисы вызывают их внутри IO.
private[cleaner] object FileService:
  private val noLinks = LinkOption.NOFOLLOW_LINKS

  def exists(path: Path): Boolean =
    Files.exists(path, noLinks)

  def pathAndParents(path: Path): List[Path] =
    Option(path.getParent) match
      case None => List(path)
      case Some(parent) => path :: pathAndParents(parent)

  private def checkPath(path: Path): Result[Unit] =
    if !exists(path) then Right(())
    else
      for
        safe <- Result.attempt {
          val attributes = Files.readAttributes(path, classOf[BasicFileAttributes], noLinks)
          val ordinary = !attributes.isSymbolicLink && !attributes.isOther
          ordinary && path.toRealPath() == path.toRealPath(noLinks)
        }
        _ <- Result.check(safe, AppError.UnsafeFile(path.toString))
      yield ()

  def checkNoLinks(path: Path): Result[Unit] =
    val absolute = path.toAbsolutePath.normalize()
    val paths = pathAndParents(absolute)
    Result.collect(paths)(checkPath).map(_ => ())

  def children(path: Path): Result[List[Path]] =
    Result.attempt {
      val stream = Files.newDirectoryStream(path)
      try
        val entries = stream.iterator().asScala.toList
        entries.sortBy(entry => entry.toString)
      finally
        stream.close()
    }

  // Собираем сам объект и все вложенные пути.
  def tree(path: Path): Result[List[Path]] =
    if Thread.currentThread().isInterrupted then
      Left(AppError.Interrupted)
    else
      for
        _ <- checkNoLinks(path)
        paths <-
          if Files.isDirectory(path, noLinks) then
            for
              entries <- children(path)
              branches <- Result.collect(entries)(tree)
            yield path :: branches.flatten
          else if Files.isRegularFile(path, noLinks) then
            Right(List(path))
          else
            Left(AppError.UnsafeFile(path.toString))
      yield paths

  def matches(mask: String, value: String): Boolean =
    val matcher = FileSystems.getDefault.getPathMatcher("glob:" + mask)
    val path = Paths.get(value.replace('\\', '/'))
    if matcher.matches(path) then
      true
    else if mask.startsWith("**/") && matches(mask.drop(3), value) then
      // Маска **/fixtures/** подходит и для fixtures в корне поиска.
      true
    else
      mask.endsWith("/**") && matches(mask.dropRight(3), value)

  def info(path: Path): Result[FileInfo] =
    for
      paths <- tree(path)
      info <- Result.attempt {
        val digest = MessageDigest.getInstance("SHA-256")
        val ordered = paths.sortBy(entry => path.relativize(entry).toString)
        var totalSize = 0L

        for entry <- ordered do
          val attributes = Files.readAttributes(entry, classOf[BasicFileAttributes], noLinks)
          val directory = attributes.isDirectory
          val size = if directory then 0L else attributes.size()
          if attributes.isRegularFile then
            totalSize = Math.addExact(totalSize, size)

          // Отпечаток учитывает путь, тип, размер и дату изменения.
          val relative = path.relativize(entry)
          val modified = attributes.lastModifiedTime().toMillis
          val line = s"$relative|$directory|$size|$modified\n"
          digest.update(line.getBytes(UTF_8))

        val attributes = Files.readAttributes(path, classOf[BasicFileAttributes], noLinks)
        val fingerprint = digest.digest().map(byte => "%02x".format(byte & 255)).mkString
        FileInfo(
          size = totalSize,
          modified = attributes.lastModifiedTime().toMillis,
          isDirectory = attributes.isDirectory,
          fingerprint = fingerprint
        )
      }
    yield info

  def move(source: Path, target: Path): Result[Unit] =
    for
      _ <- checkNoLinks(source)
      _ <- checkNoLinks(target)
      _ <- Result.check(!exists(target), AppError.Occupied(target.toString))
      sourceDisk <- Result.attempt(Files.getFileStore(source))
      targetDisk <- Result.attempt(Files.getFileStore(target.getParent))
      _ <- Result.check(sourceDisk == targetDisk, AppError.DifferentDisk)
      _ <- Result.attempt(Files.move(source, target))
    yield ()

  def deleteTree(path: Path): Result[Unit] =
    for
      paths <- tree(path)
      // Сначала удаляем содержимое каталогов, затем сами каталоги.
      _ <- Result.collect(paths.reverse) { entry =>
        for
          _ <- checkNoLinks(entry)
          _ <- Result.attempt(Files.delete(entry))
        yield ()
      }
    yield ()
