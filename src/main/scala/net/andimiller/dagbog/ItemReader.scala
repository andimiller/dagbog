package net.andimiller.dagbog

import cats.effect.IO
import fs2.io.file.{Files, Path}
import fs2.Chunk
import scodec.bits.ByteVector

trait ItemReader[T]:
  def read(path: Path)(using Files[IO]): IO[(Metadata, T)]

object ItemReader:
  given ItemReader[String] with
    def read(path: Path)(using files: Files[IO]): IO[(Metadata, String)] =
      for
        content <- files.readUtf8(path).compile.string
        parsed  <- Metadata.parse(content)
      yield parsed

  given ItemReader[FrontmatterString] with
    def read(path: Path)(using files: Files[IO]): IO[(Metadata, FrontmatterString)] =
      for
        content <- files.readUtf8(path).compile.string
        parsed  <- Metadata.parse(content)
      yield (parsed._1, FrontmatterString(content))

  given ItemReader[ByteVector] with
    def read(path: Path)(using files: Files[IO]): IO[(Metadata, ByteVector)] =
      for bytes <- files.readAll(path).compile.to(Chunk)
      yield (Metadata.empty, ByteVector.view(bytes.toArray))
