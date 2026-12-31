package FECharMaker

import java.awt.Color
import java.awt.image.BufferedImage
import scala.collection.mutable

case class PieceSettings(
    offx: Int = 0,
    offy: Int = 0,
    scale: Int = 100,
    rotate: Int = 0,
    flip_x: Boolean = false,
    border_color: Color = GameColors.DEFAULT_BORDER_COLOR
)

case class LayerSpec(
    name: String,
    front: BufferedImage,
    back: Option[BufferedImage],
    pixel_type: PixelParser.Type,
    draw_priority: Int,
    settings: PieceSettings
)

case class AntiAliasSpec(
    hair_layer: String = "hair",
    face_layer: String = "face",
    skin_indices: Set[Int],
    shadow_color: Color,
    light_color: Color
)

case class RenderRequest(
    layers: Seq[LayerSpec],
    palette: PaletteSnapshot,
    token: BufferedImage,
    anti_alias: Option[AntiAliasSpec] = None
)

case class RenderResult(
    portrait: BufferedImage,
    fesize_img: BufferedImage,
    token: BufferedImage,
    token_fesize: BufferedImage,
    unique_colors: Int,
    colors_used: Set[Int],
    color_counts: Map[Int, Int],
    visible_eye_mask: Set[(Int, Int)],
    visible_skin_mask: Set[(Int, Int)],
    visible_outline_mask: Set[(Int, Int)],
    colors_by_family: Map[String, Set[Int]],
    visible_face_red: Map[(Int, Int), Int]
)

object Renderer {
    def render(blank_portrait: BufferedImage, req: RenderRequest): RenderResult =
        val portrait = deep_copy(blank_portrait)
        val small = ImageOps.blank(portrait.getWidth() / 2, portrait.getHeight() / 2)
        val ordered = req.layers.sortBy(_.draw_priority)
        val owner = Array.fill(small.getWidth() * small.getHeight())(-1)
        val source_red = Array.fill(small.getWidth() * small.getHeight())(-1)
        val color_family = Array.fill(small.getWidth() * small.getHeight())("")

        def logical_bounds(x: Int, y: Int): Boolean =
            x >= 0 && y >= 0 && x < small.getWidth() && y < small.getHeight()

        def set_logical(x: Int, y: Int, rgb: Int, layer_idx: Int, red_idx: Int = -1, family: String = ""): Unit =
            if logical_bounds(x, y) then
                small.setRGB(x, y, rgb)
                val ox = x * 2
                val oy = y * 2
                for
                    dx <- 0 to 1
                    dy <- 0 to 1
                do portrait.setRGB(ox + dx, oy + dy, rgb)
                owner(y * small.getWidth() + x) = layer_idx
                source_red(y * small.getWidth() + x) = red_idx
                color_family(y * small.getWidth() + x) = family

        def draw_layer(layer: LayerSpec, layer_idx: Int, img: BufferedImage): Unit =
            val adjusted = adjust_img(img, layer.settings.scale / 100.0f, layer.settings.rotate, layer.settings.flip_x)
            val dx = ((layer.settings.offx / 100.0) * portrait.getWidth() / 2).toInt
            val dy = ((layer.settings.offy / 100.0) * portrait.getHeight() / 2).toInt
            for
                x <- 0 until adjusted.getWidth()
                y <- 0 until adjusted.getHeight()
                px = Color(adjusted.getRGB(x, y), true)
                if px.getAlpha() != 0
            do
                val colored = PixelParser(px, layer.pixel_type, layer.settings.border_color, req.palette)
                val red_idx = px.getRed() / 10
                val family = if red_idx == 0 then "Border" else req.palette.owner_for(layer.pixel_type, red_idx)
                set_logical(x + dx, y + dy, colored.getRGB(), layer_idx, red_idx, family)

        // all back pieces go down first, then all fronts; otherwise hairb lands on top of the face
        for (layer, idx) <- ordered.zipWithIndex do
            layer.back.foreach(img => draw_layer(layer, idx, img))
        for (layer, idx) <- ordered.zipWithIndex do
            draw_layer(layer, idx, layer.front)

        val face_layer_idx = ordered.indexWhere(_.name == "face")
        def face_pixels_where(pred: Int => Boolean): Set[(Int, Int)] =
            if face_layer_idx < 0 then Set.empty
            else
                (for
                    y <- 0 until small.getHeight()
                    x <- 0 until small.getWidth()
                    i = y * small.getWidth() + x
                    if owner(i) == face_layer_idx && pred(source_red(i))
                yield (x, y)).toSet
        val visible_eye_mask = face_pixels_where(r => r >= 1 && r <= 3)
        val visible_skin_mask = face_pixels_where(r => r >= 4 && r <= 8)
        val visible_outline_mask = face_pixels_where(_ == 0)
        val visible_face_red: Map[(Int, Int), Int] =
            if face_layer_idx < 0 then Map.empty
            else
                (for
                    y <- 0 until small.getHeight()
                    x <- 0 until small.getWidth()
                    i = y * small.getWidth() + x
                    if owner(i) == face_layer_idx && source_red(i) >= 0
                yield (x, y) -> source_red(i)).toMap

        req.anti_alias.foreach { aa =>
            val hair_idx = ordered.indexWhere(_.name == aa.hair_layer)
            val face_idx = ordered.indexWhere(_.name == aa.face_layer)
            if hair_idx >= 0 && face_idx >= 0 then
                val hair_layer = ordered(hair_idx)
                val face_layer = ordered(face_idx)
                val hair_img = adjust_img(hair_layer.front, hair_layer.settings.scale / 100.0f, hair_layer.settings.rotate, hair_layer.settings.flip_x)
                val face_img = adjust_img(face_layer.front, face_layer.settings.scale / 100.0f, face_layer.settings.rotate, face_layer.settings.flip_x)
                val hdx = ((hair_layer.settings.offx / 100.0) * portrait.getWidth() / 2).toInt
                val hdy = ((hair_layer.settings.offy / 100.0) * portrait.getHeight() / 2).toInt
                val fdx = ((face_layer.settings.offx / 100.0) * portrait.getWidth() / 2).toInt
                val fdy = ((face_layer.settings.offy / 100.0) * portrait.getHeight() / 2).toInt

                val hair_pixels = mutable.Set.empty[(Int, Int)]
                for
                    x <- 0 until hair_img.getWidth()
                    y <- 0 until hair_img.getHeight()
                    if Color(hair_img.getRGB(x, y), true).getAlpha() != 0
                    p = (x + hdx, y + hdy)
                    if logical_bounds(p._1, p._2)
                do hair_pixels += p

                val face_pixels = mutable.Map.empty[(Int, Int), Int]
                for
                    x <- 0 until face_img.getWidth()
                    y <- 0 until face_img.getHeight()
                    c = Color(face_img.getRGB(x, y), true)
                    if c.getAlpha() != 0
                    p = (x + fdx, y + fdy)
                    if logical_bounds(p._1, p._2)
                do face_pixels(p) = c.getRed() / 10

                def owner_at(p: (Int, Int)): Int =
                    owner(p._2 * small.getWidth() + p._1)

                // same shade limits as 3.1: shadow only light/normal/dark1 skin, second row only light/normal
                // this keeps dark-skin features such as eyebrows and lip lines intact
                def can_shadow(p: (Int, Int)): Boolean =
                    owner_at(p) == face_idx && face_pixels.get(p).exists(r => aa.skin_indices.contains(r) && r >= 4 && r <= 6)
                def can_light(p: (Int, Int)): Boolean =
                    owner_at(p) == face_idx && face_pixels.get(p).exists(r => aa.skin_indices.contains(r) && r >= 4 && r <= 5)

                val dark = mutable.Set.empty[(Int, Int)]
                val light = mutable.Set.empty[(Int, Int)]
                for
                    h <- hair_pixels
                    if owner_at(h) == hair_idx
                    dx <- -1 to 1
                    p1 = (h._1 + dx, h._2 + 1)
                    if logical_bounds(p1._1, p1._2) && can_shadow(p1)
                do
                    dark += p1
                    val p2 = (h._1 + dx * 2, h._2 + 2)
                    if logical_bounds(p2._1, p2._2) && can_light(p2) then light += p2

                for p <- light if !dark.contains(p) do set_logical(p._1, p._2, aa.light_color.getRGB(), face_idx, 5, "AntiAlias")
                for p <- dark do set_logical(p._1, p._2, aa.shadow_color.getRGB(), face_idx, 5, "AntiAlias")
        }

        val color_counts = mutable.Map.empty[Int, Int].withDefaultValue(0)
        for
            x <- 0 until portrait.getWidth()
            y <- 0 until portrait.getHeight()
            argb = portrait.getRGB(x, y)
            if (argb >>> 24) != 0
        do color_counts(argb) += 1

        val by_family = mutable.Map.empty[String, mutable.Set[Int]]
        for
            y <- 0 until small.getHeight()
            x <- 0 until small.getWidth()
            i = y * small.getWidth() + x
            argb = small.getRGB(x, y)
            family = color_family(i)
            if (argb >>> 24) != 0 && family.nonEmpty
        do by_family.getOrElseUpdate(family, mutable.Set.empty[Int]) += argb

        val token = ImageOps.blank(req.token.getWidth() * 2, req.token.getHeight() * 2)
        val token_small = ImageOps.blank(req.token.getWidth(), req.token.getHeight())
        for
            x <- 0 until req.token.getWidth()
            y <- 0 until req.token.getHeight()
            px = Color(req.token.getRGB(x, y), true)
            if px.getAlpha() != 0
        do
            val np = PixelParser(px, PixelParser.Type.Body, GameColors.DEFAULT_BORDER_COLOR, req.palette).getRGB()
            token_small.setRGB(x, y, np)
            for dx <- 0 to 1; dy <- 0 to 1 do token.setRGB(x * 2 + dx, y * 2 + dy, np)

        RenderResult(
            portrait,
            small,
            token,
            token_small,
            color_counts.size,
            color_counts.keySet.toSet,
            color_counts.toMap,
            visible_eye_mask,
            visible_skin_mask,
            visible_outline_mask,
            by_family.map((k, v) => k -> v.toSet).toMap,
            visible_face_red
        )
    }
