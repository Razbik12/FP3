package cleaner.ui

import cleaner.effect.IO

private[cleaner] object Console:
  def line(text: String): IO[Unit] =
    IO.delay {
      println(text)
    }

  def lines(texts: List[String]): IO[Unit] =
    IO.delay {
      for text <- texts do
        println(text)
    }
