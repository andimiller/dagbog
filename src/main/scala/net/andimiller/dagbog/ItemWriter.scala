package net.andimiller.dagbog

import cats.effect.IO
import fs2.{Chunk, Stream}
import fs2.io.file.{Files, Path}
import scodec.bits.ByteVector

trait ItemWriter[T]:
  def write(path: Path, content: T)(using Files[IO]): IO[Unit]

object ItemWriter:
  given ItemWriter[String] with
    def write(path: Path, content: String)(using files: Files[IO]): IO[Unit] =
      path.parent.fold(IO.unit)(files.createDirectories(_)) >>
        Stream.emit(content).through(files.writeUtf8(path)).compile.drain

  given ItemWriter[FrontmatterString] with
    def write(path: Path, content: FrontmatterString)(using files: Files[IO]): IO[Unit] =
      path.parent.fold(IO.unit)(files.createDirectories(_)) >>
        Stream.emit(content.value).through(files.writeUtf8(path)).compile.drain

  given ItemWriter[ByteVector] with
    def write(path: Path, content: ByteVector)(using files: Files[IO]): IO[Unit] =
      path.parent.fold(IO.unit)(files.createDirectories(_)) >>
        Stream.chunk(Chunk.byteVector(content)).through(files.writeAll(path)).compile.drain
