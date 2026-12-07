package cleaner.storage

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.Properties

// Низкоуровневые операции. Сервисы вызывают их внутри IO.
private[cleaner] object PropertyFiles:
  def read(path: Path): Properties =
    val reader = Files.newBufferedReader(path, UTF_8)
    try
      val properties = new Properties()
      properties.load(reader)
      properties
    finally
      reader.close()

  def save(path: Path, properties: Properties): Unit =
    val folder = path.getParent
    Files.createDirectories(folder)
    val temporary = Files.createTempFile(folder, "save-", ".tmp")
    try
      val writer = Files.newBufferedWriter(temporary, UTF_8)
      try
        properties.store(writer, "TemporaryCleaner")
      finally
        writer.close()

      // Готовый временный файл заменяет предыдущую версию одним действием.
      Files.move(
        temporary,
        path,
        StandardCopyOption.ATOMIC_MOVE,
        StandardCopyOption.REPLACE_EXISTING
      )
    finally
      Files.deleteIfExists(temporary)
