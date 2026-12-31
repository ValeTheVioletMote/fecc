package FECharMaker

import java.awt.Color
import java.awt.image.BufferedImage
import java.nio.file.Files

class GbaSuite extends munit.FunSuite {
    private def solid(w: Int, h: Int, color: Color): BufferedImage =
        val img = BufferedImage(w, h, BufferedImage.TYPE_INT_ARGB)
        for y <- 0 until h; x <- 0 until w do img.setRGB(x, y, color.getRGB)
        img

    test("palette build quantizes and merges into 15 opaque slots") {
        val counts = (1 to 20).map(i => {
            val c = new Color(i * 10, 255 - i * 9, i * 7)
            c.getRGB -> (i * 10)
        }).toMap
        val b = GbaPalette.build(counts, new Color(0, 200, 80))
        assertEquals(b.colors.length, 16)
        assertEquals(b.opaque_count, 15)
        assertEquals(b.merged_colors, 5)
        assert((1 to 15).contains(b.index_for(new Color(10, 246, 7).getRGB)))
        assert(b.raw.length == 16)
    }

    test("indexed image uses four-bit palette indexes and preserves transparent index zero") {
        val img = BufferedImage(8, 8, BufferedImage.TYPE_INT_ARGB)
        img.setRGB(0, 0, new Color(255, 0, 0).getRGB)
        val b = GbaPalette.build(GbaExporter.counts_of(img), new Color(0, 200, 80))
        val idx = GbaPalette.index_image(img, b)
        assertEquals(idx.getRaster.getSample(0, 0, 0), 1)
        assertEquals(idx.getRaster.getSample(1, 1, 0), 0)
        assertEquals(GbaPalette.to_gba_4bpp(idx).length, 32)
    }

    test("auto crop separates mouth from eye mask and snaps to eight pixels") {
        val mask = Set((39, 29), (49, 29), (39, 31), (49, 31), (44, 64), (48, 66))
        val (mx, my, ex, ey) = GbaPortrait.auto_crop(mask, Set.empty, Set.empty)
        assertEquals((mx, my), (32, 56))
        assertEquals((ex, ey), (32, 24))
    }

    test("eyes and mouth stay separate when only eyes use eye-color indices") {
        val eyes = Set((40, 30), (41, 30), (48, 30), (49, 30))
        val mouth_outline = Set((44, 64), (45, 64), (46, 64))
        val skin = (for x <- 30 to 60; y <- 20 to 75 if !mouth_outline.contains((x, y)) && !eyes.contains((x, y)) yield (x, y)).toSet
        val (mx, my, ex, ey) = GbaPortrait.auto_crop(eyes, mouth_outline, skin)
        assert((mx, my) != (ex, ey))
        assert(math.abs(my - 56) <= 8)
        assert(math.abs(ey - 24) <= 8)
    }

    test("generated mouth and blink frames only alter detected feature pixels") {
        val skin = new Color(200, 120, 90)
        val eye = new Color(60, 40, 30)
        val main = solid(96, 96, skin)
        val mouth = Set((44, 64), (45, 64), (46, 64))
        val brows = Set((38, 28), (39, 28), (48, 28), (49, 28))
        val eyes = Set((38, 32), (39, 32), (40, 32), (48, 32), (49, 32), (50, 32), (38, 33), (49, 33))
        for p <- mouth ++ brows ++ eyes do main.setRGB(p._1, p._2, eye.getRGB)
        val skin_mask = (for x <- 30 to 60; y <- 20 to 75 if !mouth.contains((x, y)) && !eyes.contains((x, y)) && !brows.contains((x, y)) yield (x, y)).toSet
        val palette = PaletteSnapshot(Map.empty, Map(2 -> eye, 3 -> eye, 5 -> skin))
        val face_red = (skin_mask.map(p => p -> 5) ++ mouth.map(p => p -> 7) ++ eyes.map(p => p -> 2) ++ brows.map(p => p -> 7)).toMap
        val st = GbaPortrait.create(main, eyes, mouth, skin_mask, palette, new Color(0, 200, 80), face_red)
        assertEquals(st.mouth_y, 56)
        assertEquals(st.eye_y, 24)
        val generated = GbaPortrait.refresh(st.copy(generate_mouth = true, generate_eyes = true), palette)
        val mouth_base = st.mouth_frames.head
        val mouth_open = generated.mouth_frames.head
        val mouth_mid = generated.mouth_frames(1)
        val mouth_closed = generated.mouth_frames(2)
        def differs(f: java.awt.image.BufferedImage): Boolean =
            (0 until 32).exists(x => (0 until 16).exists(y => mouth_base.getRGB(x, y) != f.getRGB(x, y)))
        assert(differs(mouth_open))
        assert(differs(mouth_mid))
        assert(!differs(mouth_closed))
        val eye_base = st.eye_frames.head
        val eye_closed = generated.eye_frames.last
        assert((0 until 32).exists(x => (0 until 16).exists(y => eye_base.getRGB(x, y) != eye_closed.getRGB(x, y))))
        // brow row stays untouched in closed-eye frame
        for (x, y) <- brows do assertEquals(eye_closed.getRGB(x - st.eye_x, y - st.eye_y), eye_base.getRGB(x - st.eye_x, y - st.eye_y))
    }

    test("chibi draft is 32x32 and only uses source colors") {
        val main = BufferedImage(96, 96, BufferedImage.TYPE_INT_ARGB)
        val colors = Vector(new Color(200, 120, 90), new Color(220, 190, 40), new Color(40, 30, 30))
        for y <- 0 until 96; x <- 0 until 96 do main.setRGB(x, y, colors((x / 8 + y / 8) % 3).getRGB)
        val chibi = GbaPortrait.build_chibi(main)
        assertEquals((chibi.getWidth, chibi.getHeight), (32, 32))
        val source_rgbs = colors.map(_.getRGB).toSet
        for y <- 0 until 32; x <- 0 until 32 do assert(source_rgbs.contains(chibi.getRGB(x, y)))
    }

    test("frame synthesis recalculates when crop moves and covers both offset eyes") {
        val skin = new Color(200, 120, 90)
        val eye = new Color(60, 40, 30)
        val main = solid(96, 96, skin)
        val decoy = Set((10, 20), (11, 20), (12, 20))
        val mouth = Set((44, 64), (45, 64), (46, 64), (47, 64))
        // left eye is higher than right eye, like a three-quarter portrait
        val left_eye = Set((38, 30), (39, 30), (40, 30), (38, 31), (39, 31))
        val right_eye = Set((50, 33), (51, 33), (52, 33), (50, 34), (51, 34))
        for p <- decoy ++ mouth ++ left_eye ++ right_eye do main.setRGB(p._1, p._2, eye.getRGB)
        val face_red = (for y <- 0 until 96; x <- 0 until 96 yield (x, y) -> (if decoy.contains((x,y)) || mouth.contains((x,y)) then 7 else if (left_eye ++ right_eye).contains((x,y)) then 2 else 5)).toMap
        val skin_mask = face_red.filter(_._2 == 5).keySet
        val palette = PaletteSnapshot(Map.empty, Map(2 -> eye, 3 -> eye, 5 -> skin))
        val st = GbaPortrait.create(main, left_eye ++ right_eye, mouth, skin_mask, palette, new Color(0, 200, 80), face_red)
        val wrong = GbaPortrait.refresh(st.copy(mouth_x = 0, mouth_y = 16, eye_x = 32, eye_y = 24, generate_mouth = true, generate_eyes = true), palette)
        val right = GbaPortrait.refresh(st.copy(generate_mouth = true, generate_eyes = true), palette)
        // moving mouth crop to the real mouth changes the generated frames
        assert((0 until 16).exists(y => (0 until 32).exists(x => wrong.mouth_frames.head.getRGB(x, y) != right.mouth_frames.head.getRGB(x, y))))
        // both eyes must change in the closed frame, even with different vertical positions
        val closed = right.eye_frames.last
        val ex = st.eye_x; val ey = st.eye_y
        def changed(eye_set: Set[(Int, Int)]): Boolean = eye_set.exists { (x, y) =>
            closed.getRGB(x - ex, y - ey) != GbaPortrait.crop(main, ex, ey, 32, 16).getRGB(x - ex, y - ey)
        }
        assert(changed(left_eye))
        assert(changed(right_eye))
    }

    test("generated mouth and blink frames keep required dimensions") {
        val main = solid(96, 96, new Color(200, 120, 90))
        val palette = PaletteSnapshot(
            Map(2 -> new Color(220, 190, 40)),
            Map(2 -> new Color(80, 50, 30), 3 -> new Color(40, 20, 20), 5 -> new Color(200, 120, 90))
        )
        val mask = Set((40, 30), (48, 30), (42, 65), (47, 67))
        val st = GbaPortrait.create(main, mask, Set.empty, Set.empty, palette, new Color(0, 200, 80))
        val generated = GbaPortrait.refresh(st.copy(generate_mouth = true, generate_eyes = true), palette)
        assertEquals(generated.mouth_frames.length, 6)
        assert(generated.mouth_frames.forall(f => f.getWidth == 32 && f.getHeight == 16))
        assertEquals(generated.eye_frames.length, 2)
        assert(generated.eye_frames.forall(f => f.getWidth == 32 && f.getHeight == 16))
    }

    test("128x112 sheet keeps bottom body rows from the 96x96 editor canvas") {
        val main = BufferedImage(96, 96, BufferedImage.TYPE_INT_ARGB)
        for y <- 20 until 96; x <- 10 until 90 do main.setRGB(x, y, new Color(200, 100, 50).getRGB)
        main.setRGB(50, 95, new Color(255, 0, 0).getRGB) // marker in the bottom editor row
        val face = GbaExporter.face_96x80(main)
        assertEquals(face.getRGB(50, 79), new Color(255, 0, 0).getRGB)
        assertEquals(face.getRGB(50, 0), 0)
    }

    test("chibi zooms the character to fill the 32x32 slot") {
        val main = BufferedImage(96, 96, BufferedImage.TYPE_INT_ARGB)
        val color = new Color(200, 120, 90)
        for y <- 30 until 66; x <- 24 until 72 do main.setRGB(x, y, color.getRGB) // 48x36 subject
        val chibi = GbaPortrait.build_chibi(main)
        val opaque = for y <- 0 until 32; x <- 0 until 32 if (chibi.getRGB(x, y) >>> 24) != 0 yield (x, y)
        val width = opaque.map(_._1).max - opaque.map(_._1).min + 1
        val height = opaque.map(_._2).max - opaque.map(_._2).min + 1
        assertEquals(width, 32)
        assertEquals(height, 32)
    }

    test("manual eye lines restrict blink synthesis to the chosen eyes") {
        val skin = new Color(200, 120, 90)
        val eye = new Color(60, 40, 30)
        val main = solid(96, 96, skin)
        val left = Set((38, 30), (39, 30), (40, 30), (38, 31), (39, 31))
        val right = Set((50, 30), (51, 30), (52, 30), (50, 31), (51, 31))
        for p <- left ++ right do main.setRGB(p._1, p._2, eye.getRGB)
        val face_red = (for y <- 0 until 96; x <- 0 until 96 yield (x, y) -> (if (left ++ right).contains((x, y)) then 2 else 5)).toMap
        val skin_mask = face_red.filter(_._2 == 5).keySet
        val palette = PaletteSnapshot(Map.empty, Map(2 -> eye, 3 -> eye, 5 -> skin))
        val base = GbaPortrait.create(main, left ++ right, Set.empty, skin_mask, palette, new Color(0, 200, 80), face_red)
        assertEquals(base.eye_x, 32); assertEquals(base.eye_y, 24)
        val generated = GbaPortrait.refresh(base.copy(generate_eyes = true, eye_lines = Vector(((38, 30), (40, 31)))), palette)
        val closed = generated.eye_frames.last
        val ex = base.eye_x; val ey = base.eye_y
        val baseCrop = GbaPortrait.crop(main, ex, ey, 32, 16)
        def changed(points: Set[(Int, Int)]): Boolean = points.exists { (x, y) =>
            closed.getRGB(x - ex, y - ey) != baseCrop.getRGB(x - ex, y - ey)
        }
        assert(changed(left))
        assert(!changed(right))
    }

    test("mouth line picks the mouth directly even when it uses outline colors") {
        val skin = new Color(200, 120, 90)
        val mouth_color = new Color(30, 20, 20)
        val brow_color = new Color(70, 45, 35)
        val main = solid(96, 96, skin)
        val mouth = Set((42, 64), (43, 64), (44, 64), (45, 64), (46, 64), (47, 64), (48, 65))
        val decoy = Set((44, 57), (45, 57), (46, 57))
        for p <- mouth do main.setRGB(p._1, p._2, mouth_color.getRGB)
        for p <- decoy do main.setRGB(p._1, p._2, brow_color.getRGB)
        val face_red = (for y <- 0 until 96; x <- 0 until 96 yield
            (x, y) -> (if mouth.contains((x, y)) then 0 else if decoy.contains((x, y)) then 7 else 5)).toMap
        val palette = PaletteSnapshot(Map.empty, Map(0 -> mouth_color, 5 -> skin, 7 -> brow_color))
        val base = GbaPortrait.create(main, Set.empty, Set.empty, face_red.filter(_._2 == 5).keySet, palette, new Color(0, 200, 80), face_red)
        val st = base.copy(mouth_x = 32, mouth_y = 56, mouth_line = Some(((42, 64), (48, 65))))
        val closed = GbaPortrait.refresh(st, palette)
        val open = GbaPortrait.refresh(st.copy(generate_mouth = true), palette)
        val base_crop = closed.mouth_frames.head
        val open_crop = open.mouth_frames.head
        def in_mouth_changed: Boolean =
            (for x <- 40 to 50; y <- 62 to 68 if base_crop.getRGB(x - 32, y - 56) != open_crop.getRGB(x - 32, y - 56) yield true).nonEmpty
        assert(in_mouth_changed)
        for (x, y) <- decoy do
            assertEquals(open_crop.getRGB(x - 32, y - 56), base_crop.getRGB(x - 32, y - 56))
    }

    test("manual eye line follows a slanted eye span and leaves the eyebrow intact") {
        val skin = new Color(200, 120, 90)
        val brow_color = new Color(60, 40, 30)
        val eye_color = new Color(45, 30, 25)
        val main = solid(96, 96, skin)
        val brow = Set((38, 27), (39, 27), (40, 27), (38, 28), (39, 28), (40, 28))
        val eye = Set((38, 31), (39, 31), (40, 31), (39, 32), (40, 32), (41, 32))
        for p <- brow do main.setRGB(p._1, p._2, brow_color.getRGB)
        for p <- eye do main.setRGB(p._1, p._2, eye_color.getRGB)
        val face_red = (for y <- 0 until 96; x <- 0 until 96 yield
            (x, y) -> (if brow.contains((x, y)) then 2 else if eye.contains((x, y)) then 7 else 5)).toMap
        val palette = PaletteSnapshot(Map.empty, Map(2 -> brow_color, 5 -> skin, 7 -> eye_color))
        val base = GbaPortrait.create(main, brow, Set.empty, face_red.filter(_._2 == 5).keySet, palette, new Color(0, 200, 80), face_red)
        val st = base.copy(eye_x = 32, eye_y = 24, eye_lines = Vector(((38, 31), (41, 32))))
        val closed = GbaPortrait.refresh(st.copy(generate_eyes = true), palette).eye_frames.last
        val base_crop = GbaPortrait.crop(main, 32, 24, 32, 16)
        def changed(points: Set[(Int, Int)]): Boolean = points.exists { (x, y) =>
            closed.getRGB(x - 32, y - 24) != base_crop.getRGB(x - 32, y - 24)
        }
        assert(changed(eye))
        assert(!changed(brow))
    }

    test("package export writes only the indexed 128x112 portrait sheet") {
        val dir = Files.createTempDirectory("fecc-gba")
        val main = BufferedImage(96, 96, BufferedImage.TYPE_INT_ARGB)
        val cols = Vector(new Color(200, 120, 90), new Color(220, 190, 40), new Color(40, 30, 30), new Color(0, 150, 100))
        for y <- 0 until 96; x <- 0 until 96 do main.setRGB(x, y, cols((x / 12 + y / 12) % 4).getRGB)
        val state = GbaPortrait.create(main, Set((44, 64), (48, 66)), Set.empty, Set.empty, PaletteSnapshot(Map.empty, Map.empty), new Color(0, 200, 80))
        val result = GbaExporter.export_package("test", state, dir)
        assert(result.isRight, result.left.toOption.getOrElse(""))
        val files = dir.toFile.listFiles().map(_.getName).toSet
        assertEquals(files, Set("test_portrait_128x112.png"))

        val sheet = Files.readAllBytes(dir.resolve("test_portrait_128x112.png"))
        def be32(b: Array[Byte], off: Int): Int = ((b(off) & 0xFF) << 24) | ((b(off + 1) & 0xFF) << 16) | ((b(off + 2) & 0xFF) << 8) | (b(off + 3) & 0xFF)
        assertEquals(be32(sheet, 16), 128)
        assertEquals(be32(sheet, 20), 112)
        assertEquals(sheet(25).toInt & 0xFF, 3)
        val sheet_img = javax.imageio.ImageIO.read(dir.resolve("test_portrait_128x112.png").toFile)
        val icm = sheet_img.getColorModel.asInstanceOf[java.awt.image.IndexColorModel]
        assertEquals(icm.getRGB(0), new java.awt.Color(0, 200, 80).getRGB)
        assertEquals(icm.getAlpha(0), 255)
        assertEquals(sheet_img.getRGB(127, 111), new java.awt.Color(0, 200, 80).getRGB)
    }
}
