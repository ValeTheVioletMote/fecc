package FECharMaker

import java.awt.Color
import scala.swing.ColorChooser
import javax.swing.colorchooser.AbstractColorChooserPanel
import javax.swing.border.LineBorder
import FECharMaker.GameColors.ColorValPalette
import scala.swing.Button
import java.awt.Dimension
import scala.swing.Dialog
import scala.swing.BoxPanel
import scala.swing.Orientation
import FECharMaker.ColorToolbox.ColorSelectDisplay
import scala.swing.Component
import scala.swing.Label
import java.awt.Graphics2D

object ColorDialog {

    class ColorShadePreview() extends Component:
        val shade_width = 50
        val shade_height = 50
        preferredSize = Dimension(1, shade_height * 2)
        override def paint(g: Graphics2D): Unit = 
            val shades = ColorDialog.shades.toSeq.sortBy( _._1 ).map(_._2)
            var x_used = 0
            for color <- shades do
                g.setColor( color )
                g.fillRect( x_used, 0, shade_width, shade_height )
                x_used = x_used + shade_width
            ColorDialog.disp.foreach( d => {
                var x_used2 = 0
                for color <- d.shades.toSeq.sortBy( _._1 ).map(_._2) do
                    g.setColor( color )
                    g.fillRect( x_used2, shade_height, shade_width, shade_height )
                    x_used2 = x_used2 + shade_width
                if x_used2 > x_used then x_used = x_used2
            } )
            val new_size = Dimension( shade_width * shades.length, shade_height * 2 )
            if peer.getSize() != new_size then
                peer.setSize( new_size )
                peer.setPreferredSize( new_size )
                peer.getParent().repaint()

    enum ReqOperation:
        case Palette( disp: ColorSelectDisplay )
        case PaletteOverride( disp: ColorSelectDisplay, local_shades: Map[Int, Color] )
        case Shade( disp: ColorSelectDisplay, local_shades: Map[Int, Color], red_index: Int )
        case Basic( init: Color , cb: Color => Unit)
        case NoOp

    private var state: ReqOperation = ReqOperation.NoOp

    private def used_colors: Set[Int] =
        disp match
            case Some(target) =>
                val by_family = FireEmblemCharacterCreator.colors_by_family
                if by_family.isEmpty then FireEmblemCharacterCreator.colors_in_use
                else by_family.filter(_._1 != target.display_name).values.flatten.toSet
            case None => FireEmblemCharacterCreator.colors_in_use

    private val chooser = new ColorChooser {
        peer.setPreviewPanel( new ColorShadePreview().peer )
        peer.addChooserPanel( PaletteChooser )
        peer.addChooserPanel( FullPaletteChooser )
        peer.addChooserPanel( InUseChooser )
    }

    def disp: Option[ColorSelectDisplay] = 
        state match {
            case ReqOperation.Palette(disp) => Some(disp)
            case ReqOperation.Shade(disp, _, _) => Some(disp)
            case ReqOperation.PaletteOverride(disp, _) => Some(disp)
            case _ => None
        }

    def shades: Map[Int, Color] =
        state match {
            case ReqOperation.Shade(_, s, ridx) => s + (ridx -> chooser.color)
            case ReqOperation.Palette(d) => ColorIndices.to_shades( d.cidxs, chooser.color ).toMap
            case ReqOperation.PaletteOverride(d, s) => s 
            case ReqOperation.Basic(_, _) => Map( 0 -> chooser.color )
            case ReqOperation.NoOp => Map()
        }
    
    private val di = new Dialog() {
        val box = BoxPanel(Orientation.Vertical)
        box.contents += chooser
        box.contents += Label("Green = color in use. Amber = palette partial overlap.")
        val btnbox = BoxPanel(Orientation.Horizontal)
        box.contents += btnbox
        btnbox.contents ++= Seq(
            Button("Ok") {
                state match {
                    case ReqOperation.Palette(disp) => {
                        disp.set_auto_palette( chooser.color )
                    }
                    case ReqOperation.Shade(disp, local_shades, ridx) => {
                        val ns = local_shades + ( ridx -> chooser.color )
                        state = ReqOperation.Shade( disp, ns , ridx ) 
                        disp.set_shades( ns )
                    }
                    case ReqOperation.PaletteOverride( disp, local_shades ) => {
                        disp.set_shades( local_shades )
                    }
                    case ReqOperation.Basic( _, cb ) => cb(chooser.color)
                    case ReqOperation.NoOp => ()
                }
                this.close()
                FireEmblemCharacterCreator.refresh_after_color_edit()
            },
            Button("Cancel") {
                this.close()
            },
            Button("Reset") {
                state match {
                    case ReqOperation.Palette(d) => chooser.color = d.color
                    case ReqOperation.Shade(d, _, i) => { 
                        state = ReqOperation.Shade( d, d.shades, i )
                        chooser.color = d.shades( i )
                    }
                    case ReqOperation.Basic(init, _) => chooser.color = init
                    case ReqOperation.PaletteOverride(d, _) => {
                        chooser.color = d.color
                        state = ReqOperation.Palette(d)
                    }
                    case ReqOperation.NoOp => ()
                }
                        
            })

        setLocationRelativeTo( FireEmblemCharacterCreator )

        contents = box
    }
    def open( color: Color, callback: Color => Unit ): Unit =
        state = ReqOperation.Basic(init=color, cb=callback)
        chooser.color = color
        PaletteChooser.buildChooser()
        FullPaletteChooser.buildChooser()
        InUseChooser.buildChooser()
        di.visible = true
    def open(color_disp: ColorSelectDisplay, red_index: Option[Int] = None ): Unit =
        red_index match {
            case Some(ri) => {
                state = ReqOperation.Shade( color_disp, local_shades= color_disp.shades, red_index= ri )
                chooser.color = color_disp.shades( ri )
            }
            case None => {
                state = ReqOperation.Palette( color_disp )
                chooser.color = color_disp.color
            }
        }

        PaletteChooser.buildChooser()
        FullPaletteChooser.buildChooser()
        InUseChooser.buildChooser()
        di.visible = true


    object PaletteChooser extends AbstractColorChooserPanel {

        override val preferredSize = Dimension(500, 300)
        def buildChooser(): Unit =
            PaletteChooser.setLayout( WrapLayout(0, 1, 1) )
            PaletteChooser.removeAll()
            disp.foreach( d => {
                for color <- d.prefabs do
                    add( make_color_button(color).peer )
            } )
        def updateChooser(): Unit = {}
        def getDisplayName(): String = "FE Prefabs"
        def getSmallDisplayIcon() = null
        def getLargeDisplayIcon() = null

        def make_color_button(color: Color): Button =
            val btn = Button("") {
                chooser.color = color
            }
            btn.preferredSize = Dimension(20,20)
            btn.background = color
            if used_colors.contains(color.getRGB) then
                btn.border = LineBorder(new Color(20, 170, 60), 3)
                btn.tooltip = ColorCodec.encode(color) + " - already in use"
            else
                btn.tooltip = ColorCodec.encode(color)
            btn
    }

    object FullPaletteChooser extends AbstractColorChooserPanel {

        override val preferredSize = Dimension(500, 300)
        def buildChooser(): Unit =
            FullPaletteChooser.setLayout( WrapLayout(0, 1, 1) )
            FullPaletteChooser.removeAll()
            disp.foreach( d => {
                for 
                    cvp <- d.cvpalettes 
                    (civ, color) <- cvp
                    if civ == ColorIndexVal.Normal
                do
                    add( (state match {
                        case ReqOperation.Palette(_) => make_palette_button( cvp )
                        case ReqOperation.PaletteOverride(_,_) => make_palette_button( cvp )
                        case _=> PaletteChooser.make_color_button( color ) 
                    }).peer )

            } )

        def updateChooser(): Unit = {}
        def getDisplayName(): String = "FE Palettes"
        def getSmallDisplayIcon() = null
        def getLargeDisplayIcon() = null

        private def palette_overlap(cvp: ColorValPalette): (Int, Int) =
            disp.map { d =>
                val cols = ColorValPalette.to_shades(cvp, d.cidxs).values.toSeq
                (cols.count(c => used_colors.contains(c.getRGB)), cols.length)
            }.getOrElse((0, 0))

        def make_palette_button(cvp: ColorValPalette): Button =
            val color_normal = ColorValPalette.normal_color( cvp )
            val btn = Button("") {
                state match {
                    case ReqOperation.Palette(d) => {
                        state = ReqOperation.PaletteOverride(d,  ColorValPalette.to_shades(cvp, d.cidxs) )
                    }
                    case ReqOperation.PaletteOverride(d, s) => { 
                        state = ReqOperation.PaletteOverride(d, ColorValPalette.to_shades(cvp, d.cidxs) )
                    }
                    case _ => ()
                }

                chooser.color = color_normal
            }
            btn.preferredSize = Dimension(20,20)
            btn.background = color_normal
            val (hits, total) = palette_overlap(cvp)
            if hits > 0 && hits == total then
                btn.border = LineBorder(new Color(20, 170, 60), 3)
                btn.tooltip = s"All $total colors already in use - saves $total palette slots"
            else if hits > 0 then
                btn.border = LineBorder(new Color(230, 150, 0), 3)
                btn.tooltip = s"$hits of $total colors already in use - saves $hits palette slots"
            else
                btn.tooltip = ColorCodec.encode(color_normal)
            btn
    }

    object InUseChooser extends AbstractColorChooserPanel {
        override val preferredSize = Dimension(500, 300)
        def buildChooser(): Unit =
            InUseChooser.setLayout( WrapLayout(0, 1, 1) )
            InUseChooser.removeAll()
            val colors = used_colors.toSeq.sorted
            if colors.isEmpty then
                add(Label("No opaque colors in the portrait yet").peer)
            else
                for rgb <- colors do
                    val color = new Color(rgb & 0xFFFFFF)
                    val btn = Button("") { chooser.color = color }
                    btn.preferredSize = Dimension(24, 24)
                    btn.background = color
                    btn.border = LineBorder(new Color(80, 80, 80), 1)
                    btn.tooltip = ColorCodec.encode(color)
                    add(btn.peer)
            revalidate()
            repaint()
        def updateChooser(): Unit = {}
        def getDisplayName(): String = "In Use"
        def getSmallDisplayIcon() = null
        def getLargeDisplayIcon() = null
    }



}