package FECharMaker

import java.awt.Color
import java.awt.RenderingHints
import java.awt.geom.AffineTransform
import java.awt.image.BufferedImage
import java.awt.image.AffineTransformOp

enum ColorIndexVal:
    case Normal
    case Darker(times: Int = 1)
    case Lighter(times: Int = 1)

object ColorIndexVal {
    private def rec_dark(color: Color, times: Int): Color =
        if times <= 1 then color.darker()
        else rec_dark(color.darker(), times - 1)

    private def rec_light(color: Color, times: Int): Color =
        if times <= 1 then color.brighter()
        else rec_light(color.brighter(), times - 1)

    def to_color(base: Color, civ: ColorIndexVal): Color =
        civ match
            case ColorIndexVal.Normal => base
            case ColorIndexVal.Darker(times) => rec_dark(base, math.max(1, times))
            case ColorIndexVal.Lighter(times) => rec_light(base, math.max(1, times))
}

type ColorIndices = Map[Int, ColorIndexVal]

object ColorIndices {
    def to_shades(cidxs: ColorIndices, color: Color): Map[Int, Color] =
        cidxs.view.mapValues(ColorIndexVal.to_color(color, _)).toMap
}

// padded #rrggbb colors for savefiles / color buttons
object ColorCodec {
    def encode(color: Color): String =
        f"#${color.getRed}%02x${color.getGreen}%02x${color.getBlue}%02x"

    def decode(value: String): Either[String, Color] =
        val raw = value.trim.stripPrefix("#")
        // 1-6 digits also accepts old unpadded saves the same way Color.decode did
        if raw.nonEmpty && raw.length <= 6 && raw.forall(is_hex) then
            Right(Color(Integer.parseInt(raw, 16)))
        else
            Left(s"Invalid color '$value' (expected #rrggbb)")

    private def is_hex(ch: Char): Boolean =
        (ch >= '0' && ch <= '9') || (ch >= 'a' && ch <= 'f') || (ch >= 'A' && ch <= 'F')
}

// immutable palette maps for one draw; stops PixelParser caching stale shades
case class PaletteSnapshot(
    body: Map[Int, Color],
    face: Map[Int, Color],
    body_owners: Map[Int, String] = Map.empty,
    face_owners: Map[Int, String] = Map.empty
):
    def owner_for(place: PixelParser.Type, red_index: Int): String =
        val owners = if place == PixelParser.Type.Body then body_owners else face_owners
        owners.getOrElse(red_index, "Other")

object PixelParser {
    enum Type:
        case Body, Face

    private val blank = Color(0, 0, 0, 0)

    def apply(pixel: Color, place: Type, border_color: Color, palette: PaletteSnapshot): Color =
        if pixel.getAlpha() == 0 then blank
        else
            val red_index = pixel.getRed() / 10
            if red_index == 0 then border_color
            else
                val shades = if place == Type.Body then palette.body else palette.face
                shades.getOrElse(red_index, Color.WHITE)

    def apply(pixel: Color, place: Type, border_color: Color, body: Map[Int, Color], face: Map[Int, Color]): Color =
        apply(pixel, place, border_color, PaletteSnapshot(body, face))
}

object ImageOps {
    def deep_copy(bi: BufferedImage): BufferedImage =
        val cm = bi.getColorModel()
        new BufferedImage(cm, bi.copyData(null), cm.isAlphaPremultiplied(), null)

    def blank(w: Int, h: Int, cm_source: Option[BufferedImage] = None): BufferedImage =
        cm_source match
            case Some(src) =>
                val cm = src.getColorModel()
                new BufferedImage(
                    cm,
                    cm.createCompatibleWritableRaster(math.max(1, w), math.max(1, h)),
                    cm.isAlphaPremultiplied(),
                    null
                )
            case None =>
                BufferedImage(math.max(1, w), math.max(1, h), BufferedImage.TYPE_INT_ARGB)

    def adjust(img: BufferedImage, scale: Double, rotate: Int, flip_x: Boolean = false): BufferedImage =
        val safe_scale = if scale.isFinite && scale > 0.0 then scale else 0.0001
        var ret = if safe_scale != 1.0 then resize(img, safe_scale) else img
        ret = if rotate != 0 then rotate_img(ret, rotate) else ret
        ret = if flip_x then flip_img(ret) else ret
        ret

    def resize(src: BufferedImage, ratio: Double): BufferedImage =
        val w = math.max(1, math.round(src.getWidth() * ratio).toInt)
        val h = math.max(1, math.round(src.getHeight() * ratio).toInt)
        val ret = blank(w, h)
        val op = AffineTransformOp(
            AffineTransform.getScaleInstance(w.toDouble / src.getWidth(), h.toDouble / src.getHeight()),
            AffineTransformOp.TYPE_NEAREST_NEIGHBOR
        )
        op.filter(src, ret)
        ret

    def rotate_img(src: BufferedImage, angle: Double): BufferedImage =
        val rads = Math.toRadians(angle)
        val sin = Math.abs(Math.sin(rads))
        val cos = Math.abs(Math.cos(rads))
        val w = src.getWidth()
        val h = src.getHeight()
        val new_w = math.max(1, math.ceil(w * cos + h * sin).toInt)
        val new_h = math.max(1, math.ceil(h * cos + w * sin).toInt)
        val rotated = blank(new_w, new_h)
        val g2d = rotated.createGraphics()
        try
            g2d.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_NEAREST_NEIGHBOR)
            val at = AffineTransform()
            at.translate(new_w / 2.0, new_h / 2.0)
            at.rotate(rads)
            at.translate(-w / 2.0, -h / 2.0)
            g2d.setTransform(at)
            g2d.drawImage(src, 0, 0, null)
        finally g2d.dispose()
        rotated

    def flip_img(src: BufferedImage): BufferedImage =
        val ret = blank(src.getWidth(), src.getHeight())
        val g2d = ret.createGraphics()
        try g2d.drawImage(src, src.getWidth(), 0, -src.getWidth(), src.getHeight(), null)
        finally g2d.dispose()
        ret
}

// old top-level names kept so existing style/call sites still work
def deep_copy(bi: BufferedImage): BufferedImage = ImageOps.deep_copy(bi)

def deep_copy_sized(w: Int, h: Int, bi: BufferedImage = FireEmblemCharacterCreator.Portrait.blank_img): BufferedImage =
    ImageOps.blank(w, h, Some(bi))

def adjust_img(img: BufferedImage, scale: Float, rotate: Int, flip_x: Boolean = false): BufferedImage =
    ImageOps.adjust(img, scale.toDouble, rotate, flip_x)

def resize_buffimg(src: BufferedImage, ratio: Double): BufferedImage =
    ImageOps.resize(src, ratio)

def rotate_buffimg(src: BufferedImage, angle: Double): BufferedImage =
    ImageOps.rotate_img(src, angle)
