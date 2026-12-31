package FECharMaker

import java.io.File
import scala.swing.{Button, CheckBox, ComboBox, Label, TextField}
import java.awt.Dimension
import javax.imageio.ImageIO
import scala.swing.Slider
import java.awt.Color
import java.awt.Insets
import scala.swing.Action

object Toolbox {

    private val ToolboxWidth = 200

    def elem_dim(elem: Elem | ElemLiteral): Dimension =
        elem match
            case ElemLiteral(comp, _, _) => comp.preferredSize
            case e: e with Elem => e.preferredSize

    class ImageSelector( search_word: String, label: String, alt_empty: Boolean = false, val pixel_parser: PixelParser.Type, horizontal: Boolean = false ) extends Elem:
        private val full_search = search_word + ".png"
        private var selected: String = ( if alt_empty then "Emptytok.png" else "Empty.png" )
        val files = Resources.base.resolve(selected).toFile
            +: Resources.list.filter(_.getName().contains( full_search ) ).toList.sorted
        private val selector = ComboBox(files.map(_.getName.replace("_"+full_search, "")))
        private val pieceHeight = 30
        selector.preferredSize = Dimension(ToolboxWidth,pieceHeight)
        private val lblbtn = Button(label) {
            PreviewSelector.populate(this)
        }
        lblbtn.preferredSize = Dimension(ToolboxWidth,pieceHeight)

        val children = Seq( ElemLiteral(lblbtn)
        , if horizontal == false then ElemLiteral(selector, rely=pieceHeight) else ElemLiteral(selector, relx=ToolboxWidth ) )

        preferredSize = Dimension(ToolboxWidth, if horizontal == false then pieceHeight*2 else pieceHeight)

        listenTo(selector.selection)
        reactions += {
            case scala.swing.event.SelectionChanged(`selector`) => FireEmblemCharacterCreator.request_redraw()
        }

        def label_text: String = lblbtn.text

        def set_by_index(idx: Int) =
            selector.selection.index = idx
        def selection_index = selector.selection.index

        def get_image() =
            ImageIO.read( files(selector.selection.index) )
        def get_back_image() =
            if( selector.selection.index == 0 ) then None
            else
                val search_for = files(selector.selection.index).getName().replace(".png", "b.png")
                Resources.list.find(f => f.getName() == search_for).map(ImageIO.read)


    class LabeledSlider( label: String, slider_min:Int= -100, slider_max:Int =100, slider_spacing:Int =50, slider_default:Int = 0,
                         on_change: Int => Unit = v => FireEmblemCharacterCreator.request_redraw() ) extends Elem:

        private val slider = new Slider() {
            majorTickSpacing = slider_spacing
            max = slider_max
            min = slider_min
            value = slider_default
            paintLabels = true
            paintTicks = true
            preferredSize = Dimension( ToolboxWidth, 50 )
        }

        private val lbl = new Label(label) { preferredSize = Dimension( 95, 30 ) }
        private val field = new TextField(slider.value.toString) {
            preferredSize = Dimension( 45, 30 )
            tooltip = "Type a value and press Enter"
        }
        private val minus = Button("-") {
            slider.value = math.max(slider_min, math.min(slider_max, slider.value - 1))
        }
        minus.preferredSize = Dimension(30, 30)
        minus.peer.setMargin(Insets(0, 0, 0, 0))
        minus.tooltip = "Decrease by 1"
        private val plus = Button("+") {
            slider.value = math.max(slider_min, math.min(slider_max, slider.value + 1))
        }
        plus.preferredSize = Dimension(30, 30)
        plus.peer.setMargin(Insets(0, 0, 0, 0))
        plus.tooltip = "Increase by 1"

        val children = Seq(
            ElemLiteral(lbl),
            ElemLiteral(field, relx=95),
            ElemLiteral(minus, relx=140),
            ElemLiteral(plus, relx=170),
            ElemLiteral(slider, 0, 30)
        )
        preferredSize = Dimension( ToolboxWidth, 80 )

        listenTo(slider, field)
        reactions += {
            case scala.swing.event.ValueChanged(`slider`) =>
                if field.text != slider.value.toString then field.text = slider.value.toString
                on_change(slider.value)
            case scala.swing.event.EditDone(`field`) =>
                val parsed = field.text.trim.toIntOption.getOrElse(slider.value)
                val clamped = math.max(slider_min, math.min(slider_max, parsed))
                field.text = clamped.toString
                if slider.value != clamped then slider.value = clamped
                else on_change(clamped)
        }

        def get_value(): Int = slider.value
        def set_value(i: Int): Unit =
            slider.value = math.max(slider_min, math.min(slider_max, i))
            if field.text != slider.value.toString then field.text = slider.value.toString


    class OffsetManipulator() extends Elem:
        val slide_offx = LabeledSlider("X Offset")
        slide_offx.set_value(0)
        val slide_offy = LabeledSlider("Y Offset")
        slide_offy.rely = slide_offx.preferredSize.height

        val slide_scale = LabeledSlider("Scale", slider_min=10, slider_max = 300, slider_spacing=50, slider_default = 100)
        slide_scale.rely = slide_offx.preferredSize.height*2

        val slide_rotate = LabeledSlider("Rotate", slider_min= -180, slider_max = 180, slider_spacing=60)
        slide_rotate.rely = slide_offx.preferredSize.height*3

        val flip = new CheckBox("Flip Horizontal") with Elem {
            preferredSize = Dimension(ToolboxWidth, 30)
            tooltip = "Mirror this piece horizontally"
            val children = Nil
        }
        flip.rely = slide_offx.preferredSize.height*4
        listenTo(flip)
        reactions += {
            case scala.swing.event.ButtonClicked(`flip`) => FireEmblemCharacterCreator.request_redraw()
        }

        def get_offx = slide_offx.get_value()
        def get_offy = slide_offy.get_value()
        def get_scale = slide_scale.get_value().toFloat / 100.0f
        def get_rotate = slide_rotate.get_value()
        def get_flip = flip.selected
        val children = Seq( slide_offx, slide_offy, slide_scale, slide_rotate, flip )

        preferredSize = Dimension(ToolboxWidth, slide_offx.preferredSize.height * 4 + 30)


    class BorderColorButton(color: Color, on_change: () => Unit = () => ()) extends Button with Elem {
        private var _color = color
        background = _color
        def set_color( new_color: Color ) =
            _color = new_color
            background = _color
        action = Action(""){
            ColorDialog.open(_color, c => {
                set_color(c)
                on_change()
            })
        }
        def get_color: Color = _color
        val children = Nil
    }

    class OptionToolbox(label_str: String, search_word: String, val draw_priority: Int
    , val pixel_parser: PixelParser.Type = PixelParser.Type.Body, alt_empty: Boolean = false)
    extends Elem:
        val oselect = ImageSelector(search_word, label_str, alt_empty, pixel_parser)
        val omanip = OffsetManipulator()
        omanip.rely = oselect.preferredSize.height
        val border_color_btn = BorderColorButton( GameColors.DEFAULT_BORDER_COLOR, () => FireEmblemCharacterCreator.request_redraw() )
        border_color_btn.preferredSize = Dimension( ToolboxWidth, 30)
        border_color_btn.rely = omanip.rely + omanip.preferredSize.height
        border_color_btn.tooltip = "Piece outline color"
        val children = Seq(oselect, omanip, border_color_btn)
        preferredSize = Dimension( ToolboxWidth, oselect.preferredSize.height + omanip.preferredSize.height + border_color_btn.preferredSize.height )
        def get_offx = omanip.get_offx
        def get_offy = omanip.get_offy
        def get_scale = omanip.get_scale
        def get_rotate = omanip.get_rotate
        def get_flip = omanip.get_flip

        def saved: SavedToolbox =
            SavedToolbox(
                oselect.selection_index,
                omanip.slide_offx.get_value(),
                omanip.slide_offy.get_value(),
                omanip.slide_scale.get_value(),
                omanip.slide_rotate.get_value(),
                border_color_btn.get_color,
                omanip.get_flip
            )

        def apply_saved( s: SavedToolbox ): Unit =
            oselect.set_by_index( s.selection_index )
            omanip.slide_offx.set_value( s.offx )
            omanip.slide_offy.set_value( s.offy )
            omanip.slide_scale.set_value( s.scale )
            omanip.slide_rotate.set_value( s.rotate )
            border_color_btn.set_color( s.border_color )
            omanip.flip.selected = s.flip_x
}
