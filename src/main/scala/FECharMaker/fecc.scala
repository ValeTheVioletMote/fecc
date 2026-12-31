package FECharMaker

/**	
 *  FireEmblemCharacterCreator created by TheFlyingMinotaur
 *  Updated by Baconmaster120
 *  Converted to Scala and updated again by Vale the Violet Mote
 *  Additional art resources provided by Iscaneus
 */

import java.awt.Color;
import java.awt.Dimension;

import javax.imageio.ImageIO;

import FECharMaker.ImagePanel;
import java.awt.image.WritableRaster;



import java.nio.file.Paths

import java.awt.Rectangle
import javax.swing.border.Border
import javax.swing.border.LineBorder
import scala.swing.FlowPanel
import scala.swing.event.EditDone
import scala.swing.event.SelectionChanged.apply
import scala.swing.event.ButtonClicked
import scala.swing.ColorChooser
import scala.swing.Window
import scala.swing.Dialog
import scala.swing.Component
import scala.swing.GridBagPanel
import scala.swing.GridPanel
import scala.swing.BorderPanel
import javax.swing.SpringLayout
import scala.swing.Graphics2D
import java.nio.file.Path
import javax.swing.JFileChooser
import javax.swing.filechooser.FileNameExtensionFilter
import java.io.File
import java.awt.image.BufferedImage
import scala.swing.Frame
import scala.swing.Orientation
import scala.swing.BoxPanel
import scala.swing.Button
import scala.swing.ComboBox
import scala.swing.Label
import scala.swing.Slider
import scala.swing.TextField
import scala.swing.Font
import java.awt.Transparency
import java.awt.RenderingHints
import java.awt.geom.AffineTransform
import java.awt.image.AffineTransformOp
import scala.swing.ScrollPane
import javax.swing.ImageIcon
import scala.swing.Alignment
import javax.swing.colorchooser.AbstractColorChooserPanel
import java.awt.FlowLayout
import FECharMaker.WrapLayout
import scala.swing.Action
import scala.collection.MapView
import FECharMaker.GameColors.{ColorValPalette, DEFAULT_BORDER_COLOR}
import FECharMaker.Toolbox.{ImageSelector, OptionToolbox}
import FECharMaker.ColorToolbox.{ColorSelectDisplay}
import java.io.FileInputStream
import java.io.FileWriter
import java.nio.file.Files
import java.util.regex.Pattern
import java.nio.charset.StandardCharsets

object DimExtensions {
    extension (dim: Dimension) {
        def +(mod_by: Int): Dimension = Dimension( dim.width + mod_by, dim.height + mod_by )
        def +(mod_tuple: (Int, Int)): Dimension = Dimension( dim.width + mod_tuple._1, dim.height + mod_tuple._2 ) 
        def +(mod_dim: Dimension): Dimension = Dimension( dim.width + mod_dim.width, dim.height + mod_dim.height ) 


        def -(mod_by: Int): Dimension = Dimension( dim.width - mod_by, dim.height - mod_by )
        def -(mod_tuple: (Int, Int)): Dimension = Dimension( dim.width - mod_tuple._1, dim.height - mod_tuple._2 ) 
        def -(mod_dim: Dimension): Dimension = Dimension( dim.width - mod_dim.width, dim.height - mod_dim.height ) 

        def *(mod_by: Int): Dimension = Dimension( dim.width * mod_by, dim.height * mod_by )
        def *(mod_tuple: (Int, Int)): Dimension = Dimension( dim.width * mod_tuple._1, dim.height * mod_tuple._2 ) 
        def *(mod_dim: Dimension): Dimension = Dimension( dim.width * mod_dim.width, dim.height * mod_dim.height ) 

        def /(mod_by: Int): Dimension = Dimension( dim.width / mod_by, dim.height / mod_by )
        def /(mod_tuple: (Int, Int)): Dimension = Dimension( dim.width / mod_tuple._1, dim.height / mod_tuple._2 ) 
        def /(mod_dim: Dimension): Dimension = Dimension( dim.width / mod_dim.width, dim.height / mod_dim.height ) 
    }
}

import DimExtensions._


trait Elem extends Component { val children: Seq[Elem | ElemLiteral] ; var relx: Int = 0 ; var rely: Int = 0 }
case class ElemLiteral (val component: Component, var relx: Int = 0, var rely: Int = 0 )

class PointPanel extends scala.swing.Panel {
    peer.setLayout(null)
    def add(comp: scala.swing.Component, x: Int, y: Int, sx: Int, sy: Int): Unit =
        comp.preferredSize = Dimension(sx, sy)
        add(comp, x, y)
    def add(comp: scala.swing.Component, x: Int, y: Int): Unit =
        val p = comp.peer
        p.setLocation(x,y)
        p.setSize(p.getPreferredSize)
        peer.add(p)

    def wipe_elems(): Unit =
        peer.removeAll()

    def render_elem(elem: Elem | ElemLiteral, absx: Int, absy: Int): Unit =
        val (comp, nAbsx, nAbsy, children) = elem match {
            case ElemLiteral( comp, relx, rely ) => (comp, absx + relx, absy + rely, Nil) 
            case e: e with Elem => (e, absx + e.relx, absy + e.rely, e.children)
        }
        this.add(comp, nAbsx , nAbsy )
        for c <- children do render_elem(c, nAbsx, nAbsy)
}


@main def fecc =
    val missing = Resources.missing_required
    if missing.nonEmpty then
        System.err.println("Missing FE character resources in " + Resources.base.toAbsolutePath)
        System.err.println("Download the latest release zip and extract its resources/ folder next to the app.")
        System.err.println("Missing: " + missing.mkString(", "))
    else FireEmblemCharacterCreator.visible = true

object Resources {
    val base: Path =
        sys.props.get("fecc.resources")
            .orElse(sys.env.get("FECC_RESOURCES"))
            .map(Paths.get(_))
            .getOrElse(Paths.get("resources"))
    val list: Seq[File] =
        Option(base.toFile.listFiles()).map(_.toIndexedSeq.sortBy(_.getName)).getOrElse(Vector.empty)
    val required = Seq("BlankPortrait.png", "BlankTok.png", "Empty.png", "Emptytok.png")
    def missing_required: Seq[String] =
        required.filter(name => !base.resolve(name).toFile.isFile)
}




object FireEmblemCharacterCreator extends Frame  {
    FireEmblemCharacterCreator.peer.setIconImage( ImageIO.read(getClass().getResource("images/tiras.png")) )

    peer.setDefaultCloseOperation( javax.swing.WindowConstants.EXIT_ON_CLOSE )

    private val GeneralPadding = 20
    private val FinalButtonsDim = Dimension( 150, 30 )
    private val FinalTextsDim = Dimension( 200 , FinalButtonsDim.height )

    trait Paneled ( var panel: ImagePanel )

    object ColorCounter extends Elem {
        private val pfx = "Unique Colors: "
        val lbl = Label(pfx)
        lbl.preferredSize = FinalTextsDim
        preferredSize = FinalTextsDim
        border = LineBorder(Color.GRAY, 1)
        val children = Seq(ElemLiteral(lbl))
        def set(num: Int) =
            lbl.text = pfx + num
    }

    object Exporter extends Elem {

        val FESmallDim = Dimension(96,96)

        private val filename_inp = TextField("base_file_name")
        filename_inp.preferredSize = FinalTextsDim

        def filename: String = filename_inp.text
        def filename_=(name: String): Unit = filename_inp.text = name 

        private val norm_export = Button("Export")(export_image(Portrait.panel.image))
        norm_export.preferredSize = FinalButtonsDim

        private val small_export = Button(s"Export ${FESmallDim.width}x${FESmallDim.height}")
            (export_image(Portrait.fesize_img, s"_${FESmallDim.width}_${FESmallDim.height}"))
        small_export.preferredSize = FinalButtonsDim

        private val token_export = Button("Export Token")(export_image(TokenImg.panel.image, "_token"))
        token_export.preferredSize = FinalButtonsDim

        private val token_small_export = Button("Token Small")
            (export_image(TokenImg.fesize_img, "_token_small"))
        token_small_export.preferredSize = FinalButtonsDim

        preferredSize = FinalTextsDim + ( 0, FinalButtonsDim.height * 4 )

        val children = Seq( ElemLiteral( filename_inp )
            , ElemLiteral(norm_export , rely = filename_inp.preferredSize.height )
            , ElemLiteral(small_export , rely = filename_inp.preferredSize.height + FinalButtonsDim.height )
            , ElemLiteral(token_export , rely = filename_inp.preferredSize.height + FinalButtonsDim.height *2 )
            , ElemLiteral(token_small_export , rely = filename_inp.preferredSize.height + FinalButtonsDim.height *3 )
        )


        def export_image(img: BufferedImage, suffix: String=""): Unit =
            val file_out = AppFiles.resolve_file(filename, suffix + ".png")
            AppFiles.export_png(img, file_out) match
                case Left(err) =>
                    Dialog.showMessage(FireEmblemCharacterCreator, s"Unable to write $file_out\n$err", "Export Error", Dialog.Message.Error)
                case Right(_) => ()
    }

    class ImageViewer(private val blank: "Portrait" | "Tok", val dim: Dimension ) extends Elem:
        private val blank_path: Path = Resources.base.resolve( "Blank"+blank+".png" )
        val panel = ImagePanel( blank_path.toString(), dim )
        val blank_img = ImageIO.read( blank_path.toFile() )
        if(blank_img == null) then println( blank_path.toString()+" is bad path!" )
        var fesize_img = blank_img
        val children = Seq( ElemLiteral(panel) )
        preferredSize = dim + (ImagePanel.border_size * 2)

    // var HAIRB = Interactable()
    val Portrait = ImageViewer("Portrait", Dimension(192,192)) 
    val TokenTB = new ImageSelector( "Token", "Token", true, PixelParser.Type.Body, horizontal = true )
    val largest_token_size = TokenTB.files.map(f => ImageIO.read(f).getWidth()).reduce( (a,b) => if a > b then a else b ) * 2
    val TokenImg = ImageViewer("Tok", Dimension(largest_token_size, largest_token_size) ) 
    val Face = OptionToolbox(label_str = "Face", search_word = "Face"
                    , draw_priority = 1, pixel_parser = PixelParser.Type.Face )
    val Armor = OptionToolbox(label_str = "Armor", search_word = "Armor", draw_priority = 0 )

    val HairTB = OptionToolbox(label_str = "Hair", search_word = "Hair", draw_priority = 2 )



    val Hair = ColorSelectDisplay(label_str = "Hair", Color(224, 216, 64, 255)
        , Map( 1 -> ColorIndexVal.Lighter(), 2 -> ColorIndexVal.Normal, 3 -> ColorIndexVal.Darker() )
        , prefabs = GameColors.HairColors )

    val Eyes = ColorSelectDisplay( label_str = "Eye/Beard", color = Color(64, 50, 25, 255)
        , Map( 1 -> ColorIndexVal.Lighter(), 2 -> ColorIndexVal.Normal, 3 -> ColorIndexVal.Darker() ) 
        , prefabs = GameColors.HairColors )

    val Skin = ColorSelectDisplay( label_str = "Skin", color = Color(0, 0, 0, 255)
        , Map( 4 -> ColorIndexVal.Lighter(), 5 -> ColorIndexVal.Normal, 6 -> ColorIndexVal.Darker()
        , 7 -> ColorIndexVal.Darker(2), 8 -> ColorIndexVal.Darker(3) )
        , prefabs = GameColors.SkinColors, cvpalettes = GameColors.SkinCVP )
    Skin.set_shades( GameColors.DEFAULT_SKIN_COLOR.map( (civ, color) => ( Skin.cidxs.find((i, ociv) => civ == ociv ).get._1 , color) ) )

    val Metal = ColorSelectDisplay( label_str =  "Metal", color = Color(100, 100, 100, 255)
        , Map(  9 -> ColorIndexVal.Lighter(), 10 -> ColorIndexVal.Normal, 11 -> ColorIndexVal.Darker() )
        , prefabs = GameColors.HairColors )
    val Trim = ColorSelectDisplay( label_str = "Trim", color = Color(247, 173, 82, 255)
        , Map(  12 -> ColorIndexVal.Lighter(), 13 -> ColorIndexVal.Normal, 14 -> ColorIndexVal.Darker() )
        , prefabs = GameColors.HairColors )
    val Cloth = ColorSelectDisplay( label_str = "Cloth" , color = Color(82, 82, 115, 255) 
        , Map(  15 -> ColorIndexVal.Lighter(), 16 -> ColorIndexVal.Normal, 17 -> ColorIndexVal.Darker() )
        , prefabs = GameColors.HairColors )
    val Leather = ColorSelectDisplay( label_str = "Leather", color = Color(148, 100, 66, 255)
        , Map(  18 -> ColorIndexVal.Lighter(), 19 -> ColorIndexVal.Normal, 20 -> ColorIndexVal.Darker() )
        , prefabs = GameColors.HairColors )
    val Accessory = ColorSelectDisplay( label_str = "Accessory", color = Color(0, 0, 0, 255)
        , Map(  9 -> ColorIndexVal.Lighter(), 10 -> ColorIndexVal.Normal, 11 -> ColorIndexVal.Darker() )
        , prefabs = GameColors.HairColors )
    val AccessoryTB = OptionToolbox( label_str = "Accessory", search_word = "Acc"
                        , draw_priority = 3, pixel_parser = PixelParser.Type.Face )


    val BodyColors = Seq( Hair, Skin, Metal, Trim, Cloth, Leather )
    val FaceColors = Seq( Eyes, Skin, Accessory, Trim, Cloth, Leather )

    var ExportFileName: TextField = TextField()
    var Sliders = Array[Slider]()
    var Boxes = Array[ComboBox[String]]()


    val Body = PointPanel()
    contents = Body 

    font = Font("Calibri", Font.Bold, 12)
    title = "Fire Emblem Character Creator v3.2.0"


    private val __color_mapping: Seq[(String, ColorSelectDisplay)] = 
        Seq( "hair" -> Hair, "eyes" -> Eyes, "skin" -> Skin, "metal" -> Metal, "trim" -> Trim
        , "cloth" -> Cloth, "leather"->Leather, "accessory" -> Accessory )

    private val __toolbox_mapping: Seq[(String, OptionToolbox)] =
        Seq( "face" -> Face, "armor" -> Armor, "hair" -> HairTB, "accessory" -> AccessoryTB )

    val color_options = __color_mapping.map(_._2).toIndexedSeq
    val toolbox_options = __toolbox_mapping.map(_._2).toIndexedSeq

    val color_mapping = __color_mapping.toMap
    val toolbox_mapping = __toolbox_mapping.toMap


    private var suppressing_redraw = false
    private var rendered_colors: Set[Int] = Set.empty
    private var rendered_by_family: Map[String, Set[Int]] = Map.empty
    private var last_render: Option[RenderResult] = None
    private var last_palette: PaletteSnapshot = PaletteSnapshot(Map.empty, Map.empty)

    def colors_in_use: Set[Int] = rendered_colors
    def colors_by_family: Map[String, Set[Int]] = rendered_by_family

    def capture_for_portrait(transparent: Color): Option[PortraitState] =
        last_render.map(r => GbaPortrait.create(r.fesize_img, r.visible_eye_mask, r.visible_outline_mask, r.visible_skin_mask, last_palette, transparent, r.visible_face_red))

    def palette_snapshot: PaletteSnapshot =
        PaletteSnapshot(
            BodyColors.flatMap(c => c.cidxs.keys.map(k => k -> c.shades(k))).toMap,
            FaceColors.flatMap(c => c.cidxs.keys.map(k => k -> c.shades(k))).toMap,
            BodyColors.flatMap(c => c.cidxs.keys.map(k => k -> c.display_name)).toMap,
            FaceColors.flatMap(c => c.cidxs.keys.map(k => k -> c.display_name)).toMap
        )

    def request_redraw(): Unit =
        if !suppressing_redraw then draw_images()

    def refresh_after_color_edit(): Unit =
        sync_aa_colors_to_skin()
        draw_images()
        PreviewSelector.refresh()

    private def skin_shade(civ: ColorIndexVal): Color =
        Skin.cidxs.collectFirst { case (idx, c) if c == civ => Skin.shades(idx) }
            .getOrElse(GameColors.DEFAULT_SKIN_COLOR(civ))

    val AntiAliasToggle = new scala.swing.CheckBox("AntiAlias") {
        preferredSize = Dimension(100, 30)
        tooltip = "Shade pixels under hair; applies on every redraw"
    }
    private var aa_shadow_custom = false
    private var aa_light_custom = false
    var AntiAliasShadow: Toolbox.BorderColorButton = null
    AntiAliasShadow = Toolbox.BorderColorButton(skin_shade(ColorIndexVal.Darker()), () => {
        aa_shadow_custom = true
        request_redraw()
    })
    AntiAliasShadow.preferredSize = Dimension(45, 30)
    AntiAliasShadow.tooltip = "AA shadow color"
    var AntiAliasLight: Toolbox.BorderColorButton = null
    AntiAliasLight = Toolbox.BorderColorButton(skin_shade(ColorIndexVal.Normal), () => {
        aa_light_custom = true
        request_redraw()
    })
    AntiAliasLight.preferredSize = Dimension(45, 30)
    AntiAliasLight.tooltip = "AA second-row color"

    private def sync_aa_colors_to_skin(): Unit =
        if !aa_shadow_custom then AntiAliasShadow.set_color(skin_shade(ColorIndexVal.Darker()))
        if !aa_light_custom then AntiAliasLight.set_color(skin_shade(ColorIndexVal.Normal))
    listenTo(AntiAliasToggle)
    reactions += {
        case ButtonClicked(`AntiAliasToggle`) => request_redraw()
    }

    private val rng = new scala.util.Random()

    private def random_index(selector: ImageSelector, allow_empty: Boolean): Int =
        val max = selector.files.length - 1
        if max <= 0 then 0
        else if allow_empty && rng.nextBoolean() then 1 + rng.nextInt(max)
        else if allow_empty then 0
        else 1 + rng.nextInt(max)

    def randomize_character(): Unit =
        suppressing_redraw = true
        try
            for tb <- toolbox_options do
                val allow_empty = tb eq AccessoryTB
                tb.oselect.set_by_index(random_index(tb.oselect, allow_empty))
                tb.omanip.slide_offx.set_value(0)
                tb.omanip.slide_offy.set_value(0)
                tb.omanip.slide_scale.set_value(100)
                tb.omanip.slide_rotate.set_value(0)
                tb.omanip.flip.selected = false
                tb.border_color_btn.set_color(GameColors.DEFAULT_BORDER_COLOR)
            TokenTB.set_by_index(random_index(TokenTB, false))
            for csd <- (BodyColors ++ FaceColors).distinct do
                if csd.cvpalettes.nonEmpty then
                    val cvp = csd.cvpalettes(rng.nextInt(csd.cvpalettes.length))
                    val base = GameColors.ColorValPalette.normal_color(cvp)
                    csd.set_shades(GameColors.ColorValPalette.to_shades(cvp, csd.cidxs), Some(base))
        finally suppressing_redraw = false
        sync_aa_colors_to_skin()
        draw_images()
        PreviewSelector.refresh()

    val RandomizeButton = Button("Randomize")(randomize_character())
    RandomizeButton.preferredSize = FinalButtonsDim
    RandomizeButton.tooltip = "Random pieces, palettes and token; resets transforms"

    object SaverLoader extends Elem {
        private val save_btn = Button("Save"){ export_savefile() }
        save_btn.preferredSize = FinalButtonsDim
        private val load_btn = Button("Load..."){ choose_and_load() }
        load_btn.preferredSize = FinalButtonsDim

        private def show_error(msg: String): Unit =
            Dialog.showMessage(FireEmblemCharacterCreator, msg, "Save/Load Error", Dialog.Message.Error)

        private def validate(data: SaveData): Option[String] =
            val missing_colors = color_mapping.keySet.diff(data.colors.keySet)
            if missing_colors.nonEmpty then return Some("Missing color entries: " + missing_colors.mkString(", "))
            val missing_tools = toolbox_mapping.keySet.diff(data.tools.keySet)
            if missing_tools.nonEmpty then return Some("Missing toolbox entries: " + missing_tools.mkString(", "))
            val bad_color = data.colors.exists { (k, v) =>
                color_mapping.get(k).exists(csd => v.shades.keySet != csd.cidxs.keySet)
            }
            if bad_color then return Some("Color shade index mismatch")
            val bad_tool = data.tools.exists { (k, v) =>
                toolbox_mapping.get(k).exists { tb =>
                    v.selection_index < 0 || v.selection_index >= tb.oselect.files.length ||
                    v.offx < -100 || v.offx > 100 || v.offy < -100 || v.offy > 100 ||
                    v.scale < 0 || v.scale > 300 || v.rotate < -180 || v.rotate > 180
                }
            }
            if bad_tool then return Some("Toolbox value outside slider range")
            if data.token_index < 0 || data.token_index >= TokenTB.files.length then return Some("Token index outside range")
            None

        private def choose_and_load(): Unit =
            val dir = AppFiles.resolve_file(Exporter.filename, ".fecc").getParent.toFile
            val chooser = new JFileChooser(if dir != null && dir.isDirectory then dir else Paths.get("").toAbsolutePath.toFile)
            chooser.setDialogTitle("Load FE Character Creator Save")
            chooser.setFileFilter(new FileNameExtensionFilter("FE Character Creator saves (*.fecc)", "fecc"))
            val preset = AppFiles.resolve_file(Exporter.filename, ".fecc").toFile
            if preset.isFile then chooser.setSelectedFile(preset)
            if chooser.showOpenDialog(FireEmblemCharacterCreator.peer) == JFileChooser.APPROVE_OPTION then
                val chosen = chooser.getSelectedFile.toPath.toAbsolutePath
                load_file(chosen).foreach { _ =>
                    Exporter.filename = chosen.toString.stripSuffix(".fecc")
                }

        private def load_file(file_in: Path): Option[Unit] =
            val parsed = for
                text <- AppFiles.load_text(file_in)
                data <- SaveCodec.parse(text)
            yield data
            parsed match
                case Left(err) =>
                    show_error(s"Could not load $file_in\n$err")
                    None
                case Right(data) =>
                    validate(data) match
                        case Some(err) =>
                            show_error(s"Could not load $file_in\n$err")
                            None
                        case None =>
                            suppressing_redraw = true
                            try
                                data.colors.foreach((k, v) => color_mapping.get(k).foreach(_.apply_saved(v)))
                                data.tools.foreach((k, v) => toolbox_mapping.get(k).foreach(_.apply_saved(v)))
                                TokenTB.set_by_index(data.token_index)
                                data.anti_alias.foreach { aa =>
                                    AntiAliasToggle.selected = aa.enabled
                                    aa_shadow_custom = true
                                    aa_light_custom = true
                                    AntiAliasShadow.set_color(aa.shadow_color)
                                    AntiAliasLight.set_color(aa.light_color)
                                }
                            finally suppressing_redraw = false
                            draw_images()
                            PreviewSelector.refresh()
                            Some(())

        private def export_savefile(): Unit =
            val data = SaveData(
                colors = color_mapping.map((k, v) => k -> v.saved).toMap,
                tools = toolbox_mapping.map((k, v) => k -> v.saved).toMap,
                token_index = TokenTB.selection_index,
                anti_alias = Some(SavedAntiAlias(AntiAliasToggle.selected, AntiAliasShadow.get_color, AntiAliasLight.get_color))
            )
            val file_out = AppFiles.resolve_file(Exporter.filename, ".fecc")
            AppFiles.save_text(file_out, SaveCodec.serialize(data)) match
                case Left(err) => show_error(s"Could not save $file_out\n$err")
                case Right(_) => ()

        preferredSize = FinalTextsDim + ( 0 , FinalButtonsDim.height )
        val children = Seq( ElemLiteral( save_btn ), ElemLiteral( load_btn, rely=FinalButtonsDim.height ) )
    }


    private var upper_right_offset = GeneralPadding
    private val row2_y = Math.max( Portrait.preferredSize.height, TokenImg.preferredSize.height)

    Body.render_elem(Portrait, upper_right_offset, 0)
    upper_right_offset += Portrait.preferredSize.width
    Body.render_elem(TokenImg, upper_right_offset, 0)
    upper_right_offset += TokenImg.preferredSize.width
    Body.render_elem(TokenTB, upper_right_offset, TokenImg.preferredSize.height - TokenTB.preferredSize.height)
    private val color_row2_xoff = TokenTB.preferredSize.width - TokenImg.preferredSize.width

    private val color_div = 4
    private var color_div_coll_x = 0
    private var color_div_largest_x = 0
    for (cd,idx) <- color_options.zipWithIndex do {
        val row = idx / color_div
        if idx % color_div == 0 then color_div_coll_x = 0
        cd.relx = color_div_coll_x
        if row == 1 then cd.relx += color_row2_xoff
        color_div_coll_x = color_div_coll_x + cd.preferredSize.width
        cd.rely = row * cd.preferredSize.height
        Body.render_elem(cd, upper_right_offset, 0)
        if color_div_coll_x > color_div_largest_x then color_div_largest_x = color_div_coll_x
    }

    upper_right_offset += (color_div_largest_x)

    for (tb, idx) <- toolbox_options.zipWithIndex do {
        tb.relx = tb.preferredSize.width * idx
        Body.render_elem(tb, GeneralPadding, row2_y)
    }

    Body.render_elem( ColorCounter, GeneralPadding + toolbox_options.length * toolbox_options(0).preferredSize.width + GeneralPadding, row2_y )

    val aa_x = ColorCounter.peer.getX()
    val aa_y = GeneralPadding + ColorCounter.peer.getY() + ColorCounter.preferredSize.height
    Body.render_elem( ElemLiteral(AntiAliasToggle), aa_x, aa_y )
    Body.render_elem( ElemLiteral(AntiAliasShadow, relx=100), aa_x, aa_y )
    Body.render_elem( ElemLiteral(AntiAliasLight, relx=145), aa_x, aa_y )

    Body.render_elem( Exporter, aa_x, aa_y + FinalButtonsDim.height )

    private val saver_y = aa_y + FinalButtonsDim.height + Exporter.preferredSize.height
    Body.render_elem( SaverLoader, aa_x, saver_y )
    Body.render_elem( ElemLiteral(RandomizeButton), aa_x, saver_y + SaverLoader.preferredSize.height )

    private val tool_height = row2_y + toolbox_options(0).preferredSize.height

    // selector popups are modal overlays now; right side is the GBA portrait / animation workspace
    val RightStage = new PortraitPanel
    RightStage.preferredSize = Dimension(330, tool_height)
    Body.render_elem( ElemLiteral(RightStage), GeneralPadding + upper_right_offset, 0 )
    upper_right_offset += RightStage.preferredSize.width


    // keep original window height; portrait panel scrolls at a usable speed instead of growing the window
    bounds = Rectangle(100, 100, GeneralPadding + upper_right_offset + GeneralPadding, tool_height + GeneralPadding * 3 )
    draw_images()



    def draw_images(): Unit =
        val palette = palette_snapshot
        def spec(name: String, tb: OptionToolbox): LayerSpec =
            LayerSpec(
                name,
                tb.oselect.get_image(),
                tb.oselect.get_back_image(),
                tb.pixel_parser,
                tb.draw_priority,
                PieceSettings(
                    offx = tb.get_offx,
                    offy = tb.get_offy,
                    scale = Math.round(tb.get_scale * 100).toInt,
                    rotate = tb.get_rotate,
                    flip_x = tb.get_flip,
                    border_color = tb.border_color_btn.get_color
                )
            )
        val layers = Seq(
            spec("face", Face),
            spec("armor", Armor),
            spec("hair", HairTB),
            spec("accessory", AccessoryTB)
        )
        val aa =
            if AntiAliasToggle.selected then
                Some(AntiAliasSpec(
                    skin_indices = Skin.cidxs.keySet,
                    shadow_color = AntiAliasShadow.get_color,
                    light_color = AntiAliasLight.get_color
                ))
            else None
        val result = Renderer.render(
            Portrait.blank_img,
            RenderRequest(layers, palette, TokenTB.get_image(), aa)
        )
        rendered_colors = result.colors_used
        rendered_by_family = result.colors_by_family
        last_render = Some(result)
        last_palette = palette
        ColorCounter.set(result.unique_colors)
        Portrait.panel.setImage(result.portrait)
        Portrait.fesize_img = result.fesize_img
        Portrait.panel.repaint()
        TokenImg.panel.setImage(result.token)
        TokenImg.fesize_img = result.token_fesize
        TokenImg.panel.repaint()

}
