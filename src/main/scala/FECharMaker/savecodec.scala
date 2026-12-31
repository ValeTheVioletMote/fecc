package FECharMaker

import java.awt.Color
import scala.collection.mutable

case class SavedColor(color: Color, shades: Map[Int, Color])

case class SavedToolbox(
    selection_index: Int,
    offx: Int,
    offy: Int,
    scale: Int,
    rotate: Int,
    border_color: Color,
    flip_x: Boolean
)

case class SavedAntiAlias(enabled: Boolean, shadow_color: Color, light_color: Color)

case class SaveData(
    colors: Map[String, SavedColor],
    tools: Map[String, SavedToolbox],
    token_index: Int,
    anti_alias: Option[SavedAntiAlias]
)

// same readable marker layout as v3, with optional sections added for 3.2
object SaveCodec {
    private val mapdelim = "::>"
    private val color_start = "===COLOR_START==="
    private val color_end = "===COLOR_END==="
    private val toolbox_start = "===TOOLBOX_START==="
    private val toolbox_end = "===TOOLBOX_END==="
    private val aa_start = "===AA_START==="
    private val aa_end = "===AA_END==="

    private def color_savestring(c: SavedColor): String =
        ColorCodec.encode(c.color) + "||" +
            c.shades.toSeq.sortBy(_._1).map((idx, col) => idx.toString + "->" + ColorCodec.encode(col)).mkString("||")

    private def color_loadstring(s: String): Either[String, SavedColor] =
        val parts = s.split("\\|\\|", -1)
        if parts.isEmpty then Left("Missing base color")
        else
            ColorCodec.decode(parts(0)).flatMap { base =>
                val shade_results = parts.drop(1).filter(_.nonEmpty).map { item =>
                    item.split("->", -1).toList match
                        case key :: value :: Nil =>
                            key.toIntOption.toRight(s"Bad shade index '$key'").flatMap { idx =>
                                ColorCodec.decode(value).map(c => idx -> c)
                            }
                        case _ => Left(s"Bad shade '$item'")
                }
                val errors = shade_results.collect { case Left(e) => e }
                if errors.nonEmpty then Left(errors.head)
                else Right(SavedColor(base, shade_results.collect { case Right(kv) => kv }.toMap))
            }

    private def toolbox_savestring(t: SavedToolbox): String =
        Seq(
            t.selection_index.toString,
            t.offx.toString,
            t.offy.toString,
            t.scale.toString,
            t.rotate.toString,
            ColorCodec.encode(t.border_color),
            if t.flip_x then "1" else "0"
        ).mkString("||")

    private def toolbox_loadstring(s: String): Either[String, SavedToolbox] =
        val p = s.split("\\|\\|", -1)
        if p.length < 6 then Left("Toolbox entry has too few fields")
        else
            val ints = (0 to 4).map(i => p(i).toIntOption.toRight(s"Bad number '${p(i)}'"))
            val color = ColorCodec.decode(p(5))
            val flip = p.lift(6).map(_ == "1").getOrElse(false)
            val errors = ints.collect { case Left(e) => e } ++ color.left.toOption
            errors.headOption match
                case Some(err) => Left(err)
                case None =>
                    Right(SavedToolbox(
                        ints(0).toOption.get,
                        ints(1).toOption.get,
                        ints(2).toOption.get,
                        ints(3).toOption.get,
                        ints(4).toOption.get,
                        color.toOption.get,
                        flip
                    ))

    def serialize(data: SaveData): String =
        val colors = data.colors.toSeq.sortBy(_._1).map((k, v) => k + mapdelim + color_savestring(v)).mkString("\n")
        val tools = data.tools.toSeq.sortBy(_._1).map((k, v) => k + mapdelim + toolbox_savestring(v)).mkString("\n")
        val aa = data.anti_alias.getOrElse(SavedAntiAlias(false, GameColors.DEFAULT_BORDER_COLOR, GameColors.DEFAULT_BORDER_COLOR))
        val aa_line = (if aa.enabled then "1" else "0") + "||" +
            ColorCodec.encode(aa.shadow_color) + "||" + ColorCodec.encode(aa.light_color)
        color_start + "\n" + colors + "\n" + color_end + "\n" +
            toolbox_start + "\n" + tools + "\n" + toolbox_end + "\n" +
            data.token_index.toString + "\n" +
            aa_start + "\n" + aa_line + "\n" + aa_end

    def parse(text: String): Either[String, SaveData] =
        val lines = text.split("\n", -1).toVector.map(_.stripSuffix("\r")).zipWithIndex.map((s, i) => (i + 1, s))
        val color_parsed = mutable.Map.empty[String, SavedColor]
        val tool_parsed = mutable.Map.empty[String, SavedToolbox]
        var section = ""
        var token_index: Option[Int] = None
        var anti_alias: Option[SavedAntiAlias] = None
        var i = 0
        while i < lines.length do
            val (line_no, raw) = lines(i)
            raw.trim match
                case s if s == color_start => section = "colors"
                case s if s == color_end => section = ""
                case s if s == toolbox_start => section = "tools"
                case s if s == toolbox_end => section = ""
                case s if s == aa_start => section = "aa"
                case s if s == aa_end => section = ""
                case s if s.isEmpty => ()
                case s if section == "colors" =>
                    val at = s.indexOf(mapdelim)
                    if at <= 0 then return Left(s"Line $line_no: expected '$mapdelim'")
                    color_loadstring(s.substring(at + mapdelim.length)) match
                        case Left(err) => return Left(s"Line $line_no: $err")
                        case Right(v) => color_parsed(s.substring(0, at)) = v
                case s if section == "tools" =>
                    val at = s.indexOf(mapdelim)
                    if at <= 0 then return Left(s"Line $line_no: expected '$mapdelim'")
                    toolbox_loadstring(s.substring(at + mapdelim.length)) match
                        case Left(err) => return Left(s"Line $line_no: $err")
                        case Right(v) => tool_parsed(s.substring(0, at)) = v
                case s if section == "aa" =>
                    val p = s.split("\\|\\|", -1)
                    if p.length != 3 then return Left(s"Line $line_no: bad anti-alias entry")
                    val enabled = p(0) match
                        case "1" => Right(true)
                        case "0" => Right(false)
                        case _ => Left(s"Line $line_no: bad anti-alias boolean")
                    val shadow = ColorCodec.decode(p(1))
                    val light = ColorCodec.decode(p(2))
                    (enabled, shadow, light) match
                        case (Right(e), Right(sh), Right(li)) => anti_alias = Some(SavedAntiAlias(e, sh, li))
                        case (Left(err), _, _) => return Left(err)
                        case (_, Left(err), _) => return Left(s"Line $line_no: $err")
                        case (_, _, Left(err)) => return Left(s"Line $line_no: $err")
                case s if section.isEmpty && token_index.isEmpty =>
                    token_index = s.toIntOption
                    if token_index.isEmpty then return Left(s"Line $line_no: bad token index '$s'")
                case _ => ()
            i += 1

        if token_index.isEmpty then Left("Missing token index")
        else Right(SaveData(color_parsed.toMap, tool_parsed.toMap, token_index.get, anti_alias))
}
