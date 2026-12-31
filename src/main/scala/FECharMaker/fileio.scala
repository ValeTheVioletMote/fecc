package FECharMaker

import java.awt.image.BufferedImage
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths, StandardOpenOption}
import javax.imageio.ImageIO
import scala.util.Try

object AppFiles {
    def resolve_file(name: String, suffix: String): Path =
        Paths.get("").resolve(name + suffix).toAbsolutePath()

    def save_text(path: Path, text: String): Either[String, Path] =
        Try(Files.writeString(
            path,
            text,
            StandardCharsets.UTF_8,
            StandardOpenOption.CREATE,
            StandardOpenOption.TRUNCATE_EXISTING,
            StandardOpenOption.WRITE
        )).toEither.left.map(_.getMessage).map(_ => path)

    def load_text(path: Path): Either[String, String] =
        Try(String(Files.readAllBytes(path), StandardCharsets.UTF_8)).toEither.left.map(_.getMessage)

    def save_bytes(path: Path, bytes: Array[Byte]): Either[String, Path] =
        Try(Files.write(path, bytes, StandardOpenOption.CREATE, StandardOpenOption.TRUNCATE_EXISTING, StandardOpenOption.WRITE))
            .toEither.left.map(_.getMessage).map(_ => path)

    def export_png(img: BufferedImage, path: Path): Either[String, Path] =
        Try {
            val out = Files.newOutputStream(path, StandardOpenOption.CREATE, StandardOpenOption.TRUNCATE_EXISTING, StandardOpenOption.WRITE)
            try
                if !ImageIO.write(img, "PNG", out) then throw java.io.IOException("No PNG writer available")
            finally out.close()
        }.toEither.left.map(_.getMessage).map(_ => path)
}
