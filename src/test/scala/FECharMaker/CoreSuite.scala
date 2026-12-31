package FECharMaker

import java.awt.Color
import java.awt.image.BufferedImage
import java.nio.file.Files

class CoreSuite extends munit.FunSuite {
    private def blank(w: Int, h: Int): BufferedImage =
        BufferedImage(w, h, BufferedImage.TYPE_INT_ARGB)

    private def index_px(red_index: Int): Color = Color(red_index * 10, 0, 0, 255)

    private def sprite(w: Int, h: Int, pixels: ((Int, Int, Int)) *): BufferedImage =
        val img = blank(w, h)
        for (x, y, red_index) <- pixels do img.setRGB(x, y, index_px(red_index).getRGB())
        img

    test("color codec pads every channel") {
        assertEquals(ColorCodec.encode(Color(1, 2, 3)), "#010203")
        assertEquals(ColorCodec.decode("#010203"), Right(Color(1, 2, 3)))
        assertEquals(ColorCodec.decode("#fff"), Right(Color(0, 15, 255)))
        assert(ColorCodec.decode("#1234567").isLeft)
        assert(ColorCodec.decode("#gggggg").isLeft)
    }

    test("scale zero and tiny scales never create zero-sized images") {
        val src = blank(4, 4)
        val zero = ImageOps.adjust(src, 0.0, 0, false)
        assertEquals(zero.getWidth(), 1)
        assertEquals(zero.getHeight(), 1)
        val tiny = ImageOps.resize(src, 0.00001)
        assertEquals(tiny.getWidth(), 1)
        assertEquals(tiny.getHeight(), 1)
    }

    test("horizontal flip mirrors pixels") {
        val src = blank(2, 1)
        src.setRGB(0, 0, Color.RED.getRGB)
        src.setRGB(1, 0, Color.BLUE.getRGB)
        val flipped = ImageOps.flip_img(src)
        assertEquals(flipped.getRGB(0, 0), Color.BLUE.getRGB)
        assertEquals(flipped.getRGB(1, 0), Color.RED.getRGB)
    }

    test("renderer counts final visible colors and keeps the first column") {
        val portrait_blank = blank(4, 4)
        val face = sprite(2, 2, (0, 0, 5), (1, 0, 6), (0, 1, 5), (1, 1, 5))
        val hair = sprite(2, 2, (1, 0, 2))
        val face_color = Color(200, 120, 90)
        val hidden_face_color = Color(40, 40, 40)
        val hair_color = Color(220, 190, 40)
        val request = RenderRequest(
            layers = Seq(
                LayerSpec("face", face, None, PixelParser.Type.Face, 1, PieceSettings()),
                LayerSpec("hair", hair, None, PixelParser.Type.Body, 2, PieceSettings())
            ),
            palette = PaletteSnapshot(Map(2 -> hair_color), Map(5 -> face_color, 6 -> hidden_face_color),
                Map(2 -> "Hair"), Map(5 -> "Skin", 6 -> "Eyes")),
            token = blank(1, 1)
        )
        val result = Renderer.render(portrait_blank, request)
        assertEquals(result.unique_colors, 2)
        assertEquals(result.colors_used, Set(face_color.getRGB, hair_color.getRGB))
        assertEquals(result.colors_by_family("Hair"), Set(hair_color.getRGB))
        assertEquals(result.colors_by_family("Skin"), Set(face_color.getRGB))
        assertEquals(result.fesize_img.getRGB(0, 0), face_color.getRGB)
        assertEquals(result.fesize_img.getRGB(1, 0), hair_color.getRGB)
        assertEquals(result.portrait.getRGB(0, 0), face_color.getRGB)
        assertEquals(result.portrait.getRGB(2, 0), hair_color.getRGB)
    }

    test("back hair is drawn behind the face") {
        val portrait_blank = blank(4, 4)
        val face = sprite(2, 2, (0, 0, 5), (1, 0, 5), (0, 1, 5), (1, 1, 5))
        val hair_front = blank(2, 2)
        val hair_back = sprite(2, 2, (0, 0, 2), (1, 1, 2))
        val skin = Color(200, 120, 90)
        val hair_color = Color(220, 190, 40)
        val request = RenderRequest(
            layers = Seq(
                LayerSpec("face", face, None, PixelParser.Type.Face, 1, PieceSettings()),
                LayerSpec("hair", hair_front, Some(hair_back), PixelParser.Type.Body, 2, PieceSettings())
            ),
            palette = PaletteSnapshot(Map(2 -> hair_color), Map(5 -> skin)),
            token = blank(1, 1)
        )
        val result = Renderer.render(portrait_blank, request)
        assertEquals(result.fesize_img.getRGB(0, 0), skin.getRGB)
        assertEquals(result.fesize_img.getRGB(1, 1), skin.getRGB)
    }

    test("anti-alias only shades downward and fades on the second row") {
        val portrait_blank = blank(6, 8)
        val face = sprite(3, 4, (0, 0, 5), (1, 0, 5), (2, 0, 5), (0, 1, 5), (1, 1, 5), (2, 1, 5),
            (0, 2, 5), (1, 2, 5), (2, 2, 5), (0, 3, 5), (1, 3, 5), (2, 3, 5))
        val hair = sprite(3, 4, (1, 0, 2))
        val skin = Color(200, 120, 90)
        val hair_color = Color(220, 190, 40)
        val shadow = Color.RED
        val light = Color.GREEN
        val request = RenderRequest(
            layers = Seq(
                LayerSpec("face", face, None, PixelParser.Type.Face, 1, PieceSettings()),
                LayerSpec("hair", hair, None, PixelParser.Type.Body, 2, PieceSettings())
            ),
            palette = PaletteSnapshot(Map(2 -> hair_color), Map(5 -> skin)),
            token = blank(1, 1),
            anti_alias = Some(AntiAliasSpec(skin_indices = Set(5), shadow_color = shadow, light_color = light))
        )
        val result = Renderer.render(portrait_blank, request)
        assertEquals(result.fesize_img.getRGB(0, 0), skin.getRGB)
        assertEquals(result.fesize_img.getRGB(2, 0), skin.getRGB)
        assertEquals(result.fesize_img.getRGB(1, 0), hair_color.getRGB)
        assertEquals(result.fesize_img.getRGB(1, 1), shadow.getRGB)
        assertEquals(result.fesize_img.getRGB(0, 1), shadow.getRGB)
        assertEquals(result.fesize_img.getRGB(2, 1), shadow.getRGB)
        assertEquals(result.fesize_img.getRGB(0, 2), skin.getRGB)
        assertEquals(result.fesize_img.getRGB(1, 2), light.getRGB)
        assertEquals(result.fesize_img.getRGB(1, 3), skin.getRGB)
    }

    test("anti-alias preserves dark skin features like eyebrows") {
        val portrait_blank = blank(6, 8)
        val face = sprite(3, 4, (0, 0, 5), (1, 0, 5), (2, 0, 5), (0, 1, 7), (1, 1, 8), (2, 1, 6),
            (0, 2, 5), (1, 2, 5), (2, 2, 5), (0, 3, 5), (1, 3, 5), (2, 3, 5))
        val hair = sprite(3, 4, (1, 0, 2))
        val skin = Color(200, 120, 90)
        val hair_color = Color(220, 190, 40)
        val palette = PaletteSnapshot(Map(2 -> hair_color), Map(5 -> skin, 6 -> Color(150, 90, 70), 7 -> Color(90, 60, 50), 8 -> Color(60, 40, 35)))
        val request = RenderRequest(
            layers = Seq(
                LayerSpec("face", face, None, PixelParser.Type.Face, 1, PieceSettings()),
                LayerSpec("hair", hair, None, PixelParser.Type.Body, 2, PieceSettings())
            ),
            palette = palette,
            token = blank(1, 1),
            anti_alias = Some(AntiAliasSpec(skin_indices = Set(4, 5, 6, 7, 8), shadow_color = Color.RED, light_color = Color.GREEN))
        )
        val result = Renderer.render(portrait_blank, request)
        // hair at (1,0): shadow at (0,1),(1,1),(2,1); dark-skin brow pixels 7/8 keep their original colors
        assertEquals(result.fesize_img.getRGB(0, 1), palette.face(7).getRGB)
        assertEquals(result.fesize_img.getRGB(1, 1), palette.face(8).getRGB)
        assertEquals(result.fesize_img.getRGB(2, 1), Color.RED.getRGB)
    }

    test("anti-alias does not overwrite layers drawn above the face") {
        val portrait_blank = blank(4, 4)
        val face = sprite(2, 2, (0, 0, 5), (1, 0, 5), (0, 1, 5), (1, 1, 5))
        val hair = sprite(2, 2, (0, 0, 2))
        val accessory = sprite(2, 2, (0, 1, 1))
        val skin = Color(200, 120, 90)
        val hair_color = Color(220, 190, 40)
        val acc_color = Color(30, 80, 220)
        val request = RenderRequest(
            layers = Seq(
                LayerSpec("face", face, None, PixelParser.Type.Face, 1, PieceSettings()),
                LayerSpec("hair", hair, None, PixelParser.Type.Body, 2, PieceSettings()),
                LayerSpec("accessory", accessory, None, PixelParser.Type.Face, 3, PieceSettings())
            ),
            palette = PaletteSnapshot(Map(2 -> hair_color), Map(1 -> acc_color, 5 -> skin)),
            token = blank(1, 1),
            anti_alias = Some(AntiAliasSpec(skin_indices = Set(5), shadow_color = Color.RED, light_color = Color.GREEN))
        )
        val result = Renderer.render(portrait_blank, request)
        assertEquals(result.fesize_img.getRGB(0, 1), acc_color.getRGB)
    }

    test("save data round-trips and keeps old saves loadable") {
        val data = SaveData(
            colors = Map("hair" -> SavedColor(Color(1, 2, 3), Map(1 -> Color(4, 5, 6)))),
            tools = Map("face" -> SavedToolbox(2, -10, 20, 100, 45, Color(56, 32, 64), true)),
            token_index = 3,
            anti_alias = Some(SavedAntiAlias(true, Color.RED, Color.GREEN))
        )
        val text = SaveCodec.serialize(data)
        assert(text.contains("#010203"))
        assertEquals(SaveCodec.parse(text), Right(data))
        assert(SaveCodec.parse("===COLOR_START===").isLeft)

        val old_text =
            """===COLOR_START===
              |hair::>#010203||1->#040506
              |===COLOR_END===
              |===TOOLBOX_START===
              |face::>2||-10||20||100||45||#382040
              |===TOOLBOX_END===
              |3""".stripMargin
        val old = SaveCodec.parse(old_text)
        assert(old.isRight)
        assertEquals(old.toOption.get.tools("face").flip_x, false)
        assertEquals(old.toOption.get.anti_alias, None)
    }

    test("file helpers write text and PNG without leaking app-level errors") {
        val dir = Files.createTempDirectory("fecc-test")
        val text_path = dir.resolve("test.fecc")
        assertEquals(AppFiles.save_text(text_path, "hello"), Right(text_path))
        assertEquals(AppFiles.load_text(text_path), Right("hello"))
        val png_path = dir.resolve("test.png")
        val img = blank(2, 2)
        img.setRGB(0, 0, Color.RED.getRGB)
        assert(AppFiles.export_png(img, png_path).isRight)
        assert(Files.size(png_path) > 0)
        assert(AppFiles.load_text(dir.resolve("missing.fecc")).isLeft)
    }
}
