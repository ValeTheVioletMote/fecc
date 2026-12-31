package FECharMaker

import java.awt.Color
import java.awt.image.{BufferedImage, IndexColorModel}
import java.nio.file.Path
import scala.collection.mutable

object GbaColor {
    def to5(v: Int): Int = math.max(0, math.min(31, (v * 31 + 127) / 255))
    def from5(v: Int): Int = (v << 3) | (v >> 2)
    def bgr555(rgb: Int): Int =
        val r = (rgb >> 16) & 0xFF
        val g = (rgb >> 8) & 0xFF
        val b = rgb & 0xFF
        to5(r) | (to5(g) << 5) | (to5(b) << 10)
    def expand_bgr555(c: Int): Int =
        from5(c & 31) << 16 | from5((c >> 5) & 31) << 8 | from5((c >> 10) & 31)
    def quantize(color: Color): Color = new Color(expand_bgr555(bgr555(color.getRGB & 0xFFFFFF)))
    def distance(a: Int, b: Int): Int =
        val dr = (a & 31) - (b & 31)
        val dg = ((a >> 5) & 31) - ((b >> 5) & 31)
        val db = ((a >> 10) & 31) - ((b >> 10) & 31)
        dr * dr + dg * dg + db * db
}

case class PaletteBuild(
    colors: Vector[Color],
    raw: Vector[Int],
    retained: Vector[(Int, Int)],
    index_for_rgb: Map[Int, Int],
    original_colors: Int,
    quantized_colors: Int,
    merged_colors: Int
):
    def opaque_count: Int = retained.length
    def index_for(rgb: Int): Int =
        val clean = rgb & 0xFFFFFF
        index_for_rgb.getOrElse(clean, {
            val key = GbaColor.bgr555(clean)
            retained.minBy((k, _) => GbaColor.distance(key, k))._2
        })

object GbaPalette {
    def build(color_counts: Map[Int, Int], transparent: Color, max_opaque: Int = 15): PaletteBuild =
        val by_key = mutable.Map.empty[Int, Long].withDefaultValue(0L)
        for (argb, count) <- color_counts if (argb >>> 24) != 0 do
            val key = GbaColor.bgr555(argb & 0xFFFFFF)
            by_key(key) = by_key(key) + count

        val ordered = by_key.toSeq.sortBy((key, count) => (-count, key))
        val keep = ordered.take(max_opaque)
        val kept_keys = keep.map(_._1)
        val used_keys = if kept_keys.isEmpty then Vector(0) else kept_keys
        val indexed_keys = keep.zipWithIndex.map((kv, i) => kv._1 -> (i + 1))

        def nearest_index(key: Int): Int =
            if indexed_keys.exists(_._1 == key) then indexed_keys.find(_._1 == key).get._2
            else indexed_keys.minBy((k, _) => GbaColor.distance(key, k))._2

        val retained = indexed_keys.map((k, i) => (k, i)).toVector
        val raw = Vector(GbaColor.bgr555(transparent.getRGB & 0xFFFFFF)) ++
            retained.sortBy(_._2).map((k, _) => k)
        val padded_raw = raw.padTo(16, 0).take(16)
        val colors = Vector(transparent) ++
            retained.sortBy(_._2).map((k, _) => new Color(GbaColor.expand_bgr555(k))) ++
            Vector.fill(math.max(0, 15 - retained.length))(Color.BLACK)
        val index_map = color_counts.keys.map(argb => {
            val rgb = argb & 0xFFFFFF
            rgb -> nearest_index(GbaColor.bgr555(rgb))
        }).toMap
        PaletteBuild(
            colors.take(16),
            padded_raw,
            retained,
            index_map,
            color_counts.count((_, c) => c > 0),
            by_key.size,
            math.max(0, by_key.size - max_opaque)
        )

    def index_image(img: BufferedImage, build: PaletteBuild): BufferedImage =
        val n = 16
        val r = Array.tabulate(n)(i => build.colors(i).getRed.toByte)
        val g = Array.tabulate(n)(i => build.colors(i).getGreen.toByte)
        val b = Array.tabulate(n)(i => build.colors(i).getBlue.toByte)
        // opaque indexed PNG: index 0 is the visible transparency-key/background color, as GBA portraits expect
        val a = Array.fill(n)(255.toByte)
        val cm = new IndexColorModel(4, n, r, g, b, a)
        val out = new BufferedImage(img.getWidth(), img.getHeight(), BufferedImage.TYPE_BYTE_INDEXED, cm)
        val raster = out.getRaster
        for
            y <- 0 until img.getHeight()
            x <- 0 until img.getWidth()
            argb = img.getRGB(x, y)
            idx = if (argb >>> 24) == 0 then 0 else build.index_for(argb & 0xFFFFFF)
        do raster.setSample(x, y, 0, idx)
        out

    def to_gba_4bpp(img: BufferedImage): Array[Byte] =
        val w = img.getWidth()
        val h = img.getHeight()
        require(w % 8 == 0 && h % 8 == 0, "4bpp image dimensions must be multiples of 8")
        val out = mutable.ArrayBuffer.empty[Byte]
        val raster = img.getRaster
        for
            ty <- 0 until h / 8
            tx <- 0 until w / 8
            py <- 0 until 8
            px <- 0 until 8 by 2
        do
            val lo = raster.getSample(tx * 8 + px, ty * 8 + py, 0) & 0xF
            val hi = raster.getSample(tx * 8 + px + 1, ty * 8 + py, 0) & 0xF
            out += ((lo | (hi << 4)) & 0xFF).toByte
        out.toArray

    def palette_bytes(raw: Vector[Int]): Array[Byte] =
        val b = mutable.ArrayBuffer.empty[Byte]
        for c <- raw.take(16) do
            b += (c & 0xFF).toByte
            b += ((c >> 8) & 0xFF).toByte
        b.toArray
}

case class PortraitState(
    main: BufferedImage,
    eye_mask: Set[(Int, Int)],
    outline_mask: Set[(Int, Int)],
    skin_mask: Set[(Int, Int)],
    mouth_x: Int,
    mouth_y: Int,
    eye_x: Int,
    eye_y: Int,
    mouth_frames: Vector[BufferedImage],
    eye_frames: Vector[BufferedImage],
    chibi: BufferedImage,
    generate_mouth: Boolean,
    generate_eyes: Boolean,
    transparent: Color,
    face_red: Map[(Int, Int), Int] = Map.empty,
    mouth_line: Option[((Int, Int), (Int, Int))] = None,
    eye_lines: Vector[((Int, Int), (Int, Int))] = Vector.empty
)

object GbaPortrait {
    val FrameW = 32
    val FrameH = 16
    val ChibiSize = 32

    def crop(img: BufferedImage, x: Int, y: Int, w: Int, h: Int): BufferedImage =
        val ret = ImageOps.blank(w, h)
        for
            yy <- 0 until h
            xx <- 0 until w
            sx = x + xx
            sy = y + yy
            if sx >= 0 && sy >= 0 && sx < img.getWidth() && sy < img.getHeight()
        do ret.setRGB(xx, yy, img.getRGB(sx, sy))
        ret

    private def snap_origin(points: Seq[(Int, Int)], w: Int, h: Int, iw: Int, ih: Int): (Int, Int) =
        if points.isEmpty then ((iw - w) / 2 / 8 * 8, (ih - h) / 2 / 8 * 8)
        else
            val cx = (points.map(_._1).min + points.map(_._1).max) / 2
            val cy = (points.map(_._2).min + points.map(_._2).max) / 2
            val ox = math.round((cx - w / 2.0) / 8.0).toInt * 8
            val oy = math.round((cy - h / 2.0) / 8.0).toInt * 8
            (math.max(0, math.min(iw - w, ox)), math.max(0, math.min(ih - h, oy)))

    private def snap_point(cx: Int, cy: Int, w: Int, h: Int): (Int, Int) =
        val ox = math.round((cx - w / 2.0) / 8.0).toInt * 8
        val oy = math.round((cy - h / 2.0) / 8.0).toInt * 8
        (math.max(0, math.min(96 - w, ox)), math.max(0, math.min(96 - h, oy)))

    private def components(points: Set[(Int, Int)]): Vector[Set[(Int, Int)]] =
        val remaining = mutable.Set.empty[(Int, Int)] ++ points
        val out = mutable.ArrayBuffer.empty[Set[(Int, Int)]]
        while remaining.nonEmpty do
            val start = remaining.head
            remaining -= start
            val stack = mutable.ArrayBuffer(start)
            val comp = mutable.Set.empty[(Int, Int)]
            while stack.nonEmpty do
                val p = stack.remove(stack.length - 1)
                comp += p
                for dx <- -1 to 1; dy <- -1 to 1 if dx != 0 || dy != 0 do
                    val n = (p._1 + dx, p._2 + dy)
                    if remaining.contains(n) then
                        remaining -= n
                        stack += n
            out += comp.toSet
        out.toVector

    private def internal_outline(outline_mask: Set[(Int, Int)], skin_mask: Set[(Int, Int)]): Set[(Int, Int)] =
        outline_mask.filter { (x, y) =>
            val skin_neighbors = (for dx <- -1 to 1; dy <- -1 to 1 if dx != 0 || dy != 0 yield (x + dx, y + dy))
                .count(skin_mask.contains)
            skin_neighbors >= 3
        }

    def auto_crop(eye_mask: Set[(Int, Int)], outline_mask: Set[(Int, Int)], skin_mask: Set[(Int, Int)]): (Int, Int, Int, Int) =
        val face_pts = skin_mask ++ eye_mask
        val face_box =
            if face_pts.isEmpty then (0, 0, 96, 96)
            else
                val xs = face_pts.map(_._1); val ys = face_pts.map(_._2)
                (xs.min, ys.min, xs.max, ys.max)
        val face_cx = (face_box._1 + face_box._3) / 2
        val face_top = face_box._2
        val face_h = math.max(1, face_box._4 - face_box._2)

        val eye_limit = face_top + face_h * 52 / 100
        val mouth_limit = face_top + face_h * 46 / 100
        val eye_pts = eye_mask.filter((_, y) => y <= eye_limit)
        val mouth_eye_pts = eye_mask.filter((_, y) => y >= mouth_limit && y > eye_limit - 2)

        val (ex, ey) =
            if eye_pts.nonEmpty then snap_origin(eye_pts.toSeq, FrameW, FrameH, 96, 96)
            else snap_point(face_cx, face_top + face_h * 30 / 100, FrameW, FrameH)

        val internal = internal_outline(outline_mask, skin_mask)
        val lower_outline = internal.filter((_, y) => y >= mouth_limit)
        val mouth_candidates =
            if mouth_eye_pts.nonEmpty then mouth_eye_pts
            else lower_outline

        val (mx, my) =
            if mouth_candidates.nonEmpty then snap_origin(mouth_candidates.toSeq, FrameW, FrameH, 96, 96)
            else snap_point(face_cx, face_top + face_h * 68 / 100, FrameW, FrameH)

        if mx == ex && my == ey then
            val niy = if my + 16 <= 80 then my + 16 else math.max(0, my - 16)
            (mx, niy, ex, ey)
        else (mx, my, ex, ey)

    private def most_common_neighbor_color(base: BufferedImage, comp: Set[(Int, Int)], excluded: Set[(Int, Int)]): Option[Color] =
        val counts = mutable.Map.empty[Int, Int].withDefaultValue(0)
        for (x, y) <- comp; dx <- -1 to 1; dy <- -1 to 1 do
            val nx = x + dx; val ny = y + dy
            if nx >= 0 && ny >= 0 && nx < base.getWidth() && ny < base.getHeight() && !excluded.contains((nx, ny)) then
                val argb = base.getRGB(nx, ny)
                if (argb >>> 24) != 0 then counts(argb) = counts(argb) + 1
        if counts.isEmpty then None else Some(new Color(counts.maxBy(_._2)._1))

    private def mouth_frames(state: PortraitState, palette: PaletteSnapshot, generate: Boolean): Vector[BufferedImage] =
        val mx = state.mouth_x; val my = state.mouth_y
        val base = crop(state.main, mx, my, FrameW, FrameH)
        if !generate then Vector.fill(6)(base)
        else
            val in_crop = (p: (Int, Int)) => p._1 >= mx && p._1 < mx + FrameW && p._2 >= my && p._2 < my + FrameH
            // mouth lines are usually drawn with dark skin shades, but can also use eye or outline indices
            val dark_skin = state.face_red.filter { case ((x, y), r) => in_crop((x, y)) && r >= 6 && r <= 8 }.keySet
            val eye_pts = state.eye_mask.filter(in_crop)
            val candidates = if dark_skin.nonEmpty then dark_skin else eye_pts
            def dist2(a: (Int, Int), b: (Int, Int)): Int =
                val dx = a._1 - b._1; val dy = a._2 - b._2
                dx * dx + dy * dy
            // A user-drawn mouth line directly marks the mouth span, independent of palette
            // classification. Sample only face feature pixels inside a narrow corridor around
            // the line so eyebrows, nose and other dark-skin features cannot steal the pick.
            val line_mouth: Option[Set[(Int, Int)]] = state.mouth_line.map { case (a, b) =>
                val (ax, ay, bx, by) = if a._1 <= b._1 then (a._1, a._2, b._1, b._2) else (b._1, b._2, a._1, a._2)
                val lo_x = math.max(mx, ax - 1)
                val hi_x = math.min(mx + FrameW - 1, bx + 1)
                def line_y(x: Int): Double =
                    if bx == ax then (ay + by) / 2.0
                    else ay + (by - ay).toDouble * (x - ax) / (bx - ax)
                def corridor(require_feature: Boolean): Set[(Int, Int)] =
                    (for
                        x <- lo_x to hi_x
                        if x >= mx && x < mx + FrameW
                        ly = math.round(line_y(x)).toInt
                        y <- math.max(my, ly - 2) to math.min(my + FrameH - 1, ly + 2)
                        (fx, fy) = (x, y)
                        if state.face_red.contains((fx, fy)) && (state.main.getRGB(fx, fy) >>> 24) != 0
                        r = state.face_red((fx, fy))
                        if !require_feature || r < 4 || r >= 6
                    yield (fx, fy)).toSet
                val feature = corridor(require_feature = true)
                if feature.nonEmpty then feature
                else
                    val all = corridor(require_feature = false)
                    if all.isEmpty then Set.empty
                    else
                        val dominant = all.groupBy(p => base.getRGB(p._1 - mx, p._2 - my)).maxBy(_._2.size)._1
                        all.filter(p => base.getRGB(p._1 - mx, p._2 - my) != dominant)
            }
            if line_mouth.exists(_.isEmpty) || (line_mouth.isEmpty && candidates.isEmpty) then Vector.fill(6)(base)
            else
                val mouth_comp: Set[(Int, Int)] = line_mouth.getOrElse {
                    // automatic fallback: choose the widest horizontal dark-skin feature in the lower-half of the crop
                    val comps = components(candidates)
                    val scored = comps.map { c =>
                        val xs = c.map(_._1 - mx); val ys = c.map(_._2 - my)
                        val width = xs.max - xs.min + 1
                        val height = ys.max - ys.min + 1
                        val cy = (ys.min + ys.max) / 2.0
                        val lower_bonus = if cy >= FrameH / 2.0 then 20.0 else cy
                        (c, width * 3 + lower_bonus - height * 2)
                    }
                    scored.maxBy(_._2)._1
                }
                val comp_cols = mouth_comp.groupBy(_._1 - mx).view.mapValues { pts =>
                    val ys = pts.map(_._2 - my)
                    (ys.min, ys.max)
                }.toMap
                val feature_colors = mouth_comp.map(p => base.getRGB(p._1 - mx, p._2 - my))
                    .filter((argb: Int) => (argb >>> 24) != 0).toSeq.distinct
                def luminance(argb: Int): Int =
                    val c = new Color(argb & 0xFFFFFF)
                    c.getRed * 3 + c.getGreen * 6 + c.getBlue
                val dark_argb = feature_colors.minBy(luminance)
                val lip_argb = feature_colors.groupBy(identity).maxBy(_._2.size)._1
                val dark_color = new Color(dark_argb & 0xFFFFFF)
                val lip_color = new Color(lip_argb & 0xFFFFFF)

                val xs = comp_cols.keys.toSeq
                val center_x = (xs.min + xs.max) / 2.0
                val half_span = math.max(1.0, (xs.max - xs.min + 1) / 2.0)

                def variant(max_height: Int, add_lip: Boolean): BufferedImage =
                    val ret = ImageOps.deep_copy(base)
                    for (cx, (top, bottom)) <- comp_cols do
                        if cx >= 0 && cx < FrameW then
                            val taper = 1.0 - 0.45 * math.abs(cx - center_x) / half_span
                            val h = math.max(1, math.min(FrameH - 2 - top, math.round(max_height * taper).toInt))
                            // keep the existing upper lip; add the requested interior rows
                            val interior_end = if add_lip then top + h - 1 else top + h
                            for y <- top + 1 to interior_end do
                                if y >= 0 && y < FrameH then ret.setRGB(cx, y, dark_color.getRGB)
                            if add_lip then
                                val bottom_y = math.min(FrameH - 2, top + h)
                                if bottom_y > top && bottom_y >= 0 && bottom_y < FrameH then
                                    ret.setRGB(cx, bottom_y, lip_color.getRGB)
                    ret

                val closed = base
                // gentle 3-step opening, stored left-to-right as FE expects: open, half, closed
                val midpoint = variant(1, add_lip = false)
                val end_frame = variant(2, add_lip = true)
                Vector(end_frame, midpoint, closed, end_frame, midpoint, closed)

    private def eye_frames(state: PortraitState, palette: PaletteSnapshot, generate: Boolean): Vector[BufferedImage] =
        val ex = state.eye_x; val ey = state.eye_y
        val base = crop(state.main, ex, ey, FrameW, FrameH)
        if !generate then Vector(base, base)
        else
            val in_crop = (p: (Int, Int)) => p._1 >= ex && p._1 < ex + FrameW && p._2 >= ey && p._2 < ey + FrameH
            val pts = state.eye_mask.filter(in_crop)
            if pts.isEmpty && state.eye_lines.isEmpty then Vector(base, base)
            else
                def luminance(argb: Int): Int =
                    val c = new Color(argb & 0xFFFFFF)
                    c.getRed * 3 + c.getGreen * 6 + c.getBlue
                val half = ImageOps.deep_copy(base)
                val closed = ImageOps.deep_copy(base)
                val fallback_skin = palette.face.get(5).getOrElse(new Color(200, 120, 90))

                if state.eye_lines.isEmpty then
                    val comps = components(pts)
                    def dist2(a: (Int, Int), b: (Int, Int)): Int =
                        val dx = a._1 - b._1; val dy = a._2 - b._2
                        dx * dx + dy * dy
                    val dark_argb = pts.map(p => base.getRGB(p._1 - ex, p._2 - ey))
                        .filter((argb: Int) => (argb >>> 24) != 0).minBy(luminance)
                    val dark = new Color(dark_argb & 0xFFFFFF)
                    for comp <- comps do
                        val bx0 = comp.map(_._1).min; val bx1 = comp.map(_._1).max
                        val by0 = comp.map(_._2).min; val by1 = comp.map(_._2).max
                        // expand the pupil/iris component to the surrounding socket so whites and lashes are covered too
                        val zx0 = math.max(ex, bx0 - 2); val zx1 = math.min(ex + FrameW - 1, bx1 + 2)
                        val zy0 = math.max(ey, by0 - 2); val zy1 = math.min(ey + FrameH - 1, by1 + 2)
                        val zone = (for { y <- zy0 to zy1; x <- zx0 to zx1
                            if state.face_red.contains((x, y)) && !state.eye_mask.contains((x, y)) } yield (x, y)).toSet ++ comp
                        val skin = most_common_neighbor_color(base, zone, pts)
                            .orElse(palette.face.get(5)).getOrElse(new Color(200, 120, 90))
                        val cx = (bx0 + bx1) / 2 - ex
                        val half_span = math.max(2.0, (zx1 - zx0) / 2.0)
                        val line_y = math.max(zy0, math.min(zy1, (by0 + by1) / 2)) - ey
                        // fill socket with skin first; keep pixels outside face (hair) untouched
                        for (x, y) <- zone do
                            closed.setRGB(x - ex, y - ey, skin.getRGB)
                            if y > by0 + (by1 - by0) / 2 then half.setRGB(x - ex, y - ey, skin.getRGB)
                        // curved closed lid line
                        for x <- zx0 to zx1 do
                            val t = math.abs((x - ex) - cx) / half_span
                            val curve = if t > 0.8 then 1 else 0
                            val ly = math.max(0, math.min(FrameH - 1, line_y + curve))
                            if state.face_red.contains((x, ly + ey)) then
                                closed.setRGB(x - ex, ly, dark.getRGB)
                        // half blink line at the mid/lower boundary of the remaining upper eye
                        val half_line = math.max(0, math.min(FrameH - 1, by0 + (by1 - by0) / 2 - ey))
                        for x <- zx0 to zx1 do
                            if state.face_red.contains((x, half_line + ey)) then half.setRGB(x - ex, half_line, dark.getRGB)
                else
                    // Manual eye lines mark the actual eye span and slope, including turned faces.
                    // Blink only the face pixels around that line, never an unrelated component.
                    val eye_infos = state.eye_lines.flatMap { case (a, b) =>
                        val (ax, ay, bx, by) =
                            if a._1 <= b._1 then (a._1, a._2, b._1, b._2)
                            else (b._1, b._2, a._1, a._2)
                        val lo_x = math.max(ex, ax)
                        val hi_x = math.min(ex + FrameW - 1, math.max(bx, ax + 1))
                        if lo_x > hi_x then None
                        else
                            val span = math.max(1, bx - ax)
                            def line_y(x: Int): Double =
                                if ax == bx then (ay + by) / 2.0
                                else ay + (by - ay).toDouble * (x - ax) / span
                            val near_eye = pts.filter { (x, y) =>
                                x >= lo_x && x <= hi_x && math.abs(y - line_y(x)) <= 2.5
                            }
                            val band = (for
                                x <- lo_x to hi_x
                                ly = line_y(x)
                                y0 = math.max(ey, math.floor(ly - 1.0).toInt)
                                y1 = math.min(ey + FrameH - 1, math.ceil(ly + 1.0).toInt)
                                y <- y0 to y1
                                if state.face_red.contains((x, y))
                            yield (x, y)).toSet
                            val zone = band ++ near_eye
                            Some((lo_x, hi_x, line_y, zone))
                    }
                    val all_zone_points = eye_infos.flatMap(_._4).toSet
                    val color_pool = all_zone_points.map(p => base.getRGB(p._1 - ex, p._2 - ey))
                        .filter((argb: Int) => (argb >>> 24) != 0)
                    val dark =
                        if color_pool.nonEmpty then new Color(color_pool.minBy(luminance) & 0xFFFFFF)
                        else palette.face.getOrElse(2, new Color(40, 30, 30))
                    for (lo_x, hi_x, line_y, zone) <- eye_infos do
                        val skin = most_common_neighbor_color(base, zone, pts)
                            .orElse(palette.face.get(5)).getOrElse(fallback_skin)
                        for (x, y) <- zone do
                            closed.setRGB(x - ex, y - ey, skin.getRGB)
                            if y > line_y(x) then half.setRGB(x - ex, y - ey, skin.getRGB)
                        for x <- lo_x to hi_x do
                            val ly_abs = math.round(line_y(x)).toInt
                            val ly = math.max(0, math.min(FrameH - 1, ly_abs - ey))
                            if state.face_red.contains((x, ly_abs)) then
                                closed.setRGB(x - ex, ly, dark.getRGB)
                                half.setRGB(x - ex, ly, dark.getRGB)
                Vector(half, closed)

    def build_chibi(main: BufferedImage, face_red: Map[(Int, Int), Int] = Map.empty): BufferedImage =
        val out = ImageOps.blank(ChibiSize, ChibiSize)
        val opaque = for
            y <- 0 until main.getHeight()
            x <- 0 until main.getWidth()
            if (main.getRGB(x, y) >>> 24) != 0
        yield (x, y)
        if opaque.isEmpty then return out
        val min_x = opaque.map(_._1).min
        val max_x = opaque.map(_._1).max
        val min_y = opaque.map(_._2).min
        val max_y = opaque.map(_._2).max
        val bw = max_x - min_x + 1
        val bh = max_y - min_y + 1
        val min_side = math.min(bw, bh)
        // zoom into a square head/bust crop (~82% of the smaller bound), keeping the top of the hair
        val side = math.max(1, math.min(min_side, math.round(min_side * 0.82).toInt))
        val face_pts = face_red.iterator.filter((_, r) => r >= 1 && r <= 8).map(_._1).toSeq
        val center_x =
            if face_pts.nonEmpty then (face_pts.map(_._1).min + face_pts.map(_._1).max) / 2
            else (min_x + max_x) / 2
        val x0 = math.max(min_x, math.min(max_x - side + 1, center_x - side / 2))
        val y0 = math.max(min_y, math.min(max_y - side + 1, min_y))
        val src = crop(main, x0, y0, side, side)
        val scale = side.toDouble / ChibiSize
        // area-mode resample: pick the most frequent existing color in each source cell (keeps palette + outlines)
        for
            oy <- 0 until ChibiSize
            ox <- 0 until ChibiSize
        do
            val sx0 = math.floor(ox * scale).toInt
            val sy0 = math.floor(oy * scale).toInt
            val sx1 = math.max(sx0 + 1, math.min(side, math.ceil((ox + 1) * scale).toInt))
            val sy1 = math.max(sy0 + 1, math.min(side, math.ceil((oy + 1) * scale).toInt))
            val counts = mutable.Map.empty[Int, Int].withDefaultValue(0)
            for y <- sy0 until sy1; x <- sx0 until sx1 do
                val argb = src.getRGB(x min (side - 1), y min (side - 1))
                if (argb >>> 24) != 0 then counts(argb) = counts(argb) + 1
            if counts.nonEmpty then
                val cx = math.min(side - 1, ((ox + 0.5) * scale).toInt)
                val cy = math.min(side - 1, ((oy + 0.5) * scale).toInt)
                val center = src.getRGB(cx, cy)
                val best = counts.maxBy((c, n) => (n, if c == center then 1 else 0))._1
                out.setRGB(ox, oy, best)
        out

    def refresh(state: PortraitState, palette: PaletteSnapshot): PortraitState =
        val mf = mouth_frames(state, palette, state.generate_mouth)
        val ef = eye_frames(state, palette, state.generate_eyes)
        state.copy(mouth_frames = mf, eye_frames = ef)

    def create(
        main: BufferedImage,
        eye_mask: Set[(Int, Int)],
        outline_mask: Set[(Int, Int)],
        skin_mask: Set[(Int, Int)],
        palette: PaletteSnapshot,
        transparent: Color,
        face_red: Map[(Int, Int), Int] = Map.empty
    ): PortraitState =
        val (mx, my, ex, ey) = auto_crop(eye_mask, outline_mask, skin_mask)
        val st = PortraitState(main, eye_mask, outline_mask, skin_mask, mx, my, ex, ey,
            Vector.empty, Vector.empty, build_chibi(main, face_red), false, false, transparent, face_red)
        refresh(st, palette)

}

case class GbaExport(paths: Vector[Path], palette: PaletteBuild, message: String)

object GbaExporter {
    def counts_of(img: BufferedImage): Map[Int, Int] =
        val m = mutable.Map.empty[Int, Int].withDefaultValue(0)
        for
            y <- 0 until img.getHeight()
            x <- 0 until img.getWidth()
            argb = img.getRGB(x, y)
            if (argb >>> 24) != 0
        do m(argb) = m(argb) + 1
        m.toMap

    private def indexed_strip(frames: Seq[BufferedImage], build: PaletteBuild): BufferedImage =
        val out = ImageOps.blank(frames.head.getWidth, frames.size * frames.head.getHeight)
        for (f, i) <- frames.zipWithIndex do
            val fi = GbaPalette.index_image(f, build)
            for y <- 0 until f.getHeight(); x <- 0 until f.getWidth() do out.setRGB(x, i * f.getHeight + y, fi.getRGB(x, y))
        out

    // Fit the full 96x96 editor canvas into the 96x80 face slot without dropping the body/armor.
    // If the opaque artwork fits in 80 rows, shift/crop transparent margin only; otherwise uniformly scale it.
    def face_96x80(main: BufferedImage): BufferedImage =
        val out = ImageOps.blank(96, 80)
        val opaque = for
            y <- 0 until main.getHeight()
            x <- 0 until main.getWidth()
            if (main.getRGB(x, y) >>> 24) != 0
        yield (x, y)
        if opaque.isEmpty then return out
        val min_y = opaque.map(_._2).min
        val max_y = opaque.map(_._2).max
        val h = max_y - min_y + 1
        if h <= 80 then
            val sy = math.max(0, math.min(main.getHeight() - 80, max_y - 79))
            for
                y <- 0 until 80
                x <- 0 until 96
                argb = if sy + y < main.getHeight() then main.getRGB(x, sy + y) else 0
                if (argb >>> 24) != 0
            do out.setRGB(x, y, argb)
        else
            val min_x = opaque.map(_._1).min
            val max_x = opaque.map(_._1).max
            val content = GbaPortrait.crop(main, min_x, min_y, max_x - min_x + 1, h)
            val scale = 80.0 / h
            val scaled = ImageOps.resize(content, scale)
            val dx = math.max(0, (96 - scaled.getWidth()) / 2)
            for y <- 0 until math.min(80, scaled.getHeight()); x <- 0 until math.min(96 - dx, scaled.getWidth()) do
                val argb = scaled.getRGB(x, y)
                if (argb >>> 24) != 0 then out.setRGB(dx + x, y, argb)
        out

    // Standard 128x112 FEBuilder/FE-Repo hackbox layout (transparent index 0 background)
    def compose_portrait_sheet(state: PortraitState): BufferedImage =
        val sheet = ImageOps.blank(128, 112)
        def blit(img: BufferedImage, dx: Int, dy: Int, w: Int, h: Int, sx: Int = 0, sy: Int = 0): Unit =
            for y <- 0 until h; x <- 0 until w do
                val argb = img.getRGB(sx + x, sy + y)
                if (argb >>> 24) != 0 then sheet.setRGB(dx + x, dy + y, argb)
        blit(face_96x80(state.main), 0, 0, 96, 80)
        blit(state.chibi, 96, 16, 32, 32)
        blit(state.eye_frames(0), 96, 48, 32, 16)
        blit(state.eye_frames(1), 96, 64, 32, 16)
        val mouth_slots = Vector((0, 80), (32, 80), (64, 80), (0, 96), (32, 96), (64, 96))
        for ((slot, frame), i) <- mouth_slots.zip(state.mouth_frames).zipWithIndex do
            blit(frame, slot._1, slot._2, 32, 16)
        blit(state.mouth_frames(2), 96, 80, 32, 16) // status-screen closed mouth slot
        sheet

    def export_package(base_name: String, state: PortraitState, dir: Path = java.nio.file.Paths.get("").toAbsolutePath()): Either[String, GbaExport] =
        if state.main.getWidth != 96 || state.main.getHeight != 96 then return Left("Main portrait must be 96x96")
        if state.chibi.getWidth != 32 || state.chibi.getHeight != 32 then return Left("Chibi must be 32x32")
        if state.mouth_frames.length != 6 || state.mouth_frames.exists(f => f.getWidth != 32 || f.getHeight != 16) then
            return Left("Mouth strip must contain six 32x16 frames")
        if state.eye_frames.length != 2 || state.eye_frames.exists(f => f.getWidth != 32 || f.getHeight != 16) then
            return Left("Blink strip must contain two 32x16 frames")
        val build = GbaPalette.build(counts_of(state.main), state.transparent)
        val sheet_idx = GbaPalette.index_image(compose_portrait_sheet(state), build)
        val path = dir.resolve(base_name + "_portrait_128x112.png").toAbsolutePath()
        AppFiles.export_png(sheet_idx, path) match
            case Left(err) => Left(s"Failed to write $path: $err")
            case Right(pp) =>
                val msg = s"Exported ${build.opaque_count}/15 opaque colors" +
                    (if build.merged_colors > 0 then s" (${build.merged_colors} merged)" else "")
                Right(GbaExport(Vector(pp), build, msg))

}
