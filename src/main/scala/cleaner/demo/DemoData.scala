package cleaner.demo

import cleaner.effect.IOResult
import cleaner.ui.Console
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths}
import java.nio.file.attribute.FileTime

object DemoData:
  private val sampleFiles = List(
    "build.sbt",
    "target/result.txt",
    "notes.tmp",
    "video.part",
    "important.keep.tmp",
    "fixtures/test.tmp",
    "build/my-work.txt",
    ".cache/my-data.txt"
  )

  private def createSample(): IOResult[String] =
    IOResult.attempt {
      val base = Paths.get("demo/sample").toAbsolutePath.normalize()
      if Files.exists(base) then
        "Папка demo/sample уже существует."
      else
        val fiveDays = 5L * 24 * 60 * 60 * 1000
        val oldTime = FileTime.fromMillis(System.currentTimeMillis() - fiveDays)
        for name <- sampleFiles do
          val path = base.resolve(name)
          val text = "Учебный файл: " + name
          Files.createDirectories(path.getParent)
          Files.writeString(path, text, UTF_8)
          Files.setLastModifiedTime(path, oldTime)
        "Пример создан. Профиль full найдёт target, notes.tmp, video.part."
    }

  def main(args: Array[String]): Unit =
    val program = createSample().io.flatMap {
      case Left(error) => Console.line(error.message)
      case Right(message) => Console.line(message)
    }
    program.unsafeRun()
