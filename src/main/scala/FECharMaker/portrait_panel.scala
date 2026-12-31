package FECharMaker

import java.awt.{BasicStroke, Color, Dimension, RenderingHints}
import java.awt.event.{MouseAdapter, MouseEvent, MouseWheelEvent, MouseWheelListener}
import java.awt.image.BufferedImage
import javax.swing.border.LineBorder
import scala.swing.{BorderPanel, BoxPanel, Button, CheckBox, Component, Dialog, FlowPanel, Graphics2D, Label, Orientation, ScrollPane, ToggleButton}
import javax.swing.Timer
import scala.swing.event.ButtonClicked

class PortraitPanel extends BorderPanel {
    preferredSize = Dimension(330, 640)
    border = LineBorder(Color.GRAY, 5)

    private val main_scale = 1.5
    private var state: Option[PortraitState] = None
    private var captured_palette: PaletteSnapshot = PaletteSnapshot(Map.empty, Map.empty)
    private var syncing_controls = false
    private var cached_main: BufferedImage = null
    private var cached_transparent: Int = Int.MinValue
    private var cached_palette_text = ""

    private class MainCanvas extends Component {
        preferredSize = Dimension((96 * main_scale).toInt + 4, (96 * main_scale).toInt + 4)
        private var marquee_phase = 0f
        private val marquee_timer = new Timer(75, _ => {
            marquee_phase = (marquee_phase + 1.5f) % 12f
            if state.nonEmpty then repaint()
        })
        marquee_timer.start()
        peer.addMouseListener(new MouseAdapter {
            override def mouseClicked(e: MouseEvent): Unit =
                val lx = math.max(0, math.min(95, ((e.getX - 2) / main_scale).toInt))
                val ly = math.max(0, math.min(95, ((e.getY - 2) / main_scale).toInt))
                handle_pick(lx, ly)
        })
        override def paintComponent(g: Graphics2D): Unit =
            g.setColor(new Color(235, 235, 235))
            g.fillRect(0, 0, size.width, size.height)
            state.foreach { s =>
                g.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_NEAREST_NEIGHBOR)
                val side = (96 * main_scale).toInt
                g.drawImage(s.main, 2, 2, side, side, null)
                val mouth_rect = (2 + (s.mouth_x * main_scale).toInt, 2 + (s.mouth_y * main_scale).toInt,
                    (32 * main_scale).toInt - 1, (16 * main_scale).toInt - 1)
                val eye_rect = (2 + (s.eye_x * main_scale).toInt, 2 + (s.eye_y * main_scale).toInt,
                    (32 * main_scale).toInt - 1, (16 * main_scale).toInt - 1)

                def marquee(rect: (Int, Int, Int, Int), color: Color): Unit =
                    val (x, y, w, h) = rect
                    g.setStroke(new BasicStroke(1f))
                    g.setColor(color)
                    g.drawRect(x, y, w, h)
                    g.setStroke(new BasicStroke(1f, BasicStroke.CAP_BUTT, BasicStroke.JOIN_MITER, 1f, Array(6f, 6f), marquee_phase))
                    g.setColor(Color.BLACK)
                    g.drawRect(x, y, w, h)

                marquee(mouth_rect, new Color(20, 180, 70))
                marquee(eye_rect, new Color(230, 150, 0))

                def sx(x: Int): Int = 2 + (x * main_scale).toInt
                def sy(y: Int): Int = 2 + (y * main_scale).toInt
                s.mouth_line.foreach { case (a, b) =>
                    g.setColor(new Color(20, 180, 70))
                    g.setStroke(new BasicStroke(2f))
                    g.drawLine(sx(a._1), sy(a._2), sx(b._1), sy(b._2))
                    g.fillOval(sx(a._1) - 2, sy(a._2) - 2, 5, 5)
                    g.fillOval(sx(b._1) - 2, sy(b._2) - 2, 5, 5)
                }
                for ((a, b)) <- s.eye_lines do
                    g.setColor(new Color(0, 200, 220))
                    g.setStroke(new BasicStroke(2f))
                    g.drawLine(sx(a._1), sy(a._2), sx(b._1), sy(b._2))
                    g.fillOval(sx(a._1) - 2, sy(a._2) - 2, 5, 5)
                    g.fillOval(sx(b._1) - 2, sy(b._2) - 2, 5, 5)
            }
            mouth_first.foreach { case (x, y) =>
                g.setColor(new Color(20, 180, 70))
                g.fillOval(2 + (x * main_scale).toInt - 2, 2 + (y * main_scale).toInt - 2, 5, 5)
            }
            eye_first.foreach { case (x, y) =>
                g.setColor(new Color(0, 200, 220))
                g.fillOval(2 + (x * main_scale).toInt - 2, 2 + (y * main_scale).toInt - 2, 5, 5)
            }
            if pick_target.nonEmpty then
                val msg =
                    if pick_target == "mouth" then
                        if mouth_first.isEmpty then "Click the first end of the mouth"
                        else "Click the other end of the mouth"
                    else if eye_first.isEmpty then
                        val n = state.map(_.eye_lines.size).getOrElse(0)
                        if n == 0 then "Click the first corner of an eye"
                        else s"Click the first corner of the next eye ($n eye(s) set)"
                    else "Click the other corner of this eye"
                g.setColor(new Color(0, 0, 0, 200))
                g.fillRect(4, 4, size.width - 8, 20)
                g.setColor(Color.WHITE)
                g.drawString(msg, 8, 18)
    }

    private class FramesCanvas(columns: Int, frame_w: Int, frame_h: Int, frame_scale: Int) extends Component {
        var frames: Vector[BufferedImage] = Vector.empty
        private var last_pref = Dimension(1, 1)
        preferredSize = Dimension(columns * frame_w * frame_scale + 4, frame_h * frame_scale + 4)
        def set_frames(fs: Vector[BufferedImage]): Unit =
            frames = fs
            val rows = math.max(1, (fs.length + columns - 1) / columns)
            val next = Dimension(columns * frame_w * frame_scale + 4, rows * frame_h * frame_scale + 4)
            if next != last_pref then
                last_pref = next
                preferredSize = next
                revalidate()
            repaint()
        override def paintComponent(g: Graphics2D): Unit =
            g.setColor(new Color(70, 70, 70))
            g.fillRect(0, 0, size.width, size.height)
            g.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_NEAREST_NEIGHBOR)
            for (f, i) <- frames.zipWithIndex do
                val x = 2 + (i % columns) * frame_w * frame_scale
                val y = 2 + (i / columns) * frame_h * frame_scale
                g.drawImage(f, x, y, frame_w * frame_scale, frame_h * frame_scale, null)
    }

    private val main_canvas = new MainCanvas
    private val mouth_canvas = new FramesCanvas(3, 32, 16, 1)
    private val eye_canvas = new FramesCanvas(2, 32, 16, 1)
    private val chibi_canvas = new FramesCanvas(1, 32, 32, 2)
    private val status = new Label("Capture a portrait first") { preferredSize = Dimension(280, 18) }
    private val palette_label = new Label("") { preferredSize = Dimension(280, 18) }

    private def row(comps: Component*): FlowPanel = new FlowPanel(comps*)

    private def wrap_slider(s: Toolbox.LabeledSlider): PointPanel =
        val p = new PointPanel
        p.preferredSize = s.preferredSize
        // Add only the actual controls, not the bare LabeledSlider wrapper panel:
        // that empty wrapper sits on top of its children and, once it gets a mouse
        // listener (fast wheel handler), swallows every click meant for the slider,
        // field and +/- buttons.
        for c <- s.children do p.render_elem(c, 0, 0)
        p
    private def clamp_crop(v: Int, max: Int): Int = math.max(0, math.min(max, v))
    private var pick_target: String = ""
    private var mouth_first: Option[(Int, Int)] = None
    private var eye_first: Option[(Int, Int)] = None

    private def handle_pick(x: Int, y: Int): Unit =
        if pick_target == "mouth" then
            mouth_first match
                case None =>
                    mouth_first = Some((x, y))
                    status.text = s"Mouth start $x,$y; click the other end"
                    main_canvas.repaint()
                case Some(a) =>
                    mouth_first = None
                    pick_target = ""
                    state.foreach { s =>
                        state = Some(GbaPortrait.refresh(s.copy(mouth_line = Some((a, (x, y)))), captured_palette))
                    }
                    update_ui()
                    status.text = s"Mouth line ${a._1},${a._2} -> $x,$y (crop unchanged)"
        else if pick_target == "eyes" then
            eye_first match
                case None =>
                    eye_first = Some((x, y))
                    status.text = s"Eye start $x,$y; click the other corner of this eye"
                    main_canvas.repaint()
                case Some(a) =>
                    eye_first = None
                    val n = state.map { s =>
                        val lines = (s.eye_lines :+ (a, (x, y))).takeRight(2)
                        state = Some(GbaPortrait.refresh(s.copy(eye_lines = lines), captured_palette))
                        lines.size
                    }.getOrElse(0)
                    update_ui()
                    status.text = s"Eye line ${a._1},${a._2} -> $x,$y ($n eye line(s) set); click another eye or release Pick Eyes"

    private def apply_crop(mx: Int, my: Int, ex: Int, ey: Int): Unit =
        state.foreach { s =>
            val next = s.copy(
                mouth_x = clamp_crop(mx, 64),
                mouth_y = clamp_crop(my, 80),
                eye_x = clamp_crop(ex, 64),
                eye_y = clamp_crop(ey, 80)
            )
            state = Some(GbaPortrait.refresh(next, captured_palette))
            update_ui()
        }

    private val mouth_x_slider = Toolbox.LabeledSlider("Mouth X", 0, 64, 16, 0,
        v => if !syncing_controls then state.foreach(s => apply_crop(v, s.mouth_y, s.eye_x, s.eye_y)))
    private val mouth_y_slider = Toolbox.LabeledSlider("Mouth Y", 0, 80, 16, 0,
        v => if !syncing_controls then state.foreach(s => apply_crop(s.mouth_x, v, s.eye_x, s.eye_y)))
    private val eye_x_slider = Toolbox.LabeledSlider("Eyes X", 0, 64, 16, 0,
        v => if !syncing_controls then state.foreach(s => apply_crop(s.mouth_x, s.mouth_y, v, s.eye_y)))
    private val eye_y_slider = Toolbox.LabeledSlider("Eyes Y", 0, 80, 16, 0,
        v => if !syncing_controls then state.foreach(s => apply_crop(s.mouth_x, s.mouth_y, s.eye_x, v)))
    private val mouth_x_panel = wrap_slider(mouth_x_slider)
    private val mouth_y_panel = wrap_slider(mouth_y_slider)
    private val eye_x_panel = wrap_slider(eye_x_slider)
    private val eye_y_panel = wrap_slider(eye_y_slider)

    private val gen_mouth = new CheckBox("Gen Mouth") { preferredSize = Dimension(130, 24) }
    private val gen_eyes = new CheckBox("Gen Blink") { preferredSize = Dimension(130, 24) }
    private val transparent_color = new Color(0, 190, 80)
    private var transparent_btn: Toolbox.BorderColorButton = null
    transparent_btn = Toolbox.BorderColorButton(transparent_color, () => {
        state.foreach { s =>
            state = Some(s.copy(transparent = transparent_btn.get_color))
            cached_transparent = Int.MinValue
            update_info()
        }
    })
    transparent_btn.preferredSize = Dimension(40, 24)
    transparent_btn.tooltip = "GBA palette index 0 / transparency sentinel"

    private def update_info(): Unit =
        state match
            case None =>
                status.text = "Capture a portrait first"
                palette_label.text = ""
                cached_palette_text = ""
            case Some(s) =>
                if (cached_main ne s.main) || cached_transparent != s.transparent.getRGB then
                    val build = GbaPalette.build(GbaExporter.counts_of(s.main), s.transparent)
                    cached_main = s.main
                    cached_transparent = s.transparent.getRGB
                    cached_palette_text = s"GBA colors ${build.quantized_colors}, merged ${build.merged_colors}"
                palette_label.text = cached_palette_text
                status.text = s"Mouth ${s.mouth_x},${s.mouth_y}  Eyes ${s.eye_x},${s.eye_y}"

    private def update_ui(): Unit =
        syncing_controls = true
        state.foreach { s =>
            mouth_x_slider.set_value(s.mouth_x)
            mouth_y_slider.set_value(s.mouth_y)
            eye_x_slider.set_value(s.eye_x)
            eye_y_slider.set_value(s.eye_y)
            gen_mouth.selected = s.generate_mouth
            gen_eyes.selected = s.generate_eyes
            mouth_canvas.set_frames(s.mouth_frames)
            eye_canvas.set_frames(s.eye_frames)
            chibi_canvas.set_frames(Vector(s.chibi))
        }
        syncing_controls = false
        main_canvas.repaint()
        update_info()

    private def render_from_editor(): Unit =
        pick_target = ""
        mouth_first = None
        eye_first = None
        pick_eyes_btn.selected = false
        FireEmblemCharacterCreator.capture_for_portrait(transparent_btn.get_color) match
            case None => status.text = "Nothing rendered yet"
            case Some(s) =>
                captured_palette = FireEmblemCharacterCreator.palette_snapshot
                cached_main = null
                state = Some(GbaPortrait.refresh(s, captured_palette))
                update_ui()

    private def auto_crops(): Unit =
        state.foreach { s =>
            val (mx, my, ex, ey) = GbaPortrait.auto_crop(s.eye_mask, s.outline_mask, s.skin_mask)
            apply_crop(mx, my, ex, ey)
        }

    private def refresh_frames(): Unit =
        state.foreach { s =>
            state = Some(GbaPortrait.refresh(s, captured_palette))
            update_ui()
        }

    private def export_package(): Unit =
        state match
            case None => status.text = "Capture a portrait first"
            case Some(s) =>
                GbaExporter.export_package(FireEmblemCharacterCreator.Exporter.filename, s) match
                    case Left(err) => Dialog.showMessage(FireEmblemCharacterCreator, err, "GBA Export Error", Dialog.Message.Error)
                    case Right(done) =>
                        status.text = s"Export OK (${done.paths.size} files)"
                        status.tooltip = done.paths.map(_.getFileName.toString).mkString(", ")
                        palette_label.text = s"GBA colors ${done.palette.quantized_colors}, merged ${done.palette.merged_colors}"

    private val render_btn = Button("Render")(render_from_editor())
    private val auto_btn = Button("Auto Crops")(auto_crops())
    private val export_btn = Button("Export GBA")(export_package())
    private val pick_mouth_btn = Button("Pick Mouth") {
        if state.isEmpty then render_from_editor()
        if state.nonEmpty then
            pick_eyes_btn.selected = false
            mouth_first = None
            eye_first = None
            pick_target = "mouth"
            state = state.map(s => s.copy(mouth_line = None))
            refresh_frames()
            status.text = "Click the first end of the mouth line"
    }
    private val pick_eyes_btn = new ToggleButton("Pick Eyes") {
        preferredSize = Dimension(120, 26)
        tooltip = "Pressed = eye-picking mode; release when done"
    }
    for b <- Seq(render_btn, auto_btn, export_btn, pick_mouth_btn, pick_eyes_btn) do
        b.preferredSize = Dimension(120, 26)

    listenTo(gen_mouth, gen_eyes, pick_eyes_btn)
    reactions += {
        case ButtonClicked(`pick_eyes_btn`) =>
            if pick_eyes_btn.selected then
                if state.isEmpty then render_from_editor()
                if state.nonEmpty then
                    pick_eyes_btn.selected = true
                    mouth_first = None
                    eye_first = None
                    pick_target = "eyes"
                    state.foreach(s => state = Some(s.copy(eye_lines = Vector.empty)))
                    refresh_frames()
                    status.text = "Picking eyes: click both corners of each eye, then release Pick Eyes"
                else
                    pick_eyes_btn.selected = false
                    pick_target = ""
            else
                pick_target = ""
                mouth_first = None
                eye_first = None
                status.text = s"Using ${state.map(_.eye_lines.size).getOrElse(0)} eye line(s)"
        case ButtonClicked(`gen_mouth`) =>
            state.foreach(s => state = Some(s.copy(generate_mouth = gen_mouth.selected)))
            refresh_frames()
        case ButtonClicked(`gen_eyes`) =>
            state.foreach(s => state = Some(s.copy(generate_eyes = gen_eyes.selected)))
            refresh_frames()
    }

    private val content = new BoxPanel(Orientation.Vertical) {
        contents += row(new Label("GBA Portrait Mode"))
        contents += main_canvas
        contents += row(new Label("Mouth frames 32x16"))
        contents += mouth_canvas
        contents += row(new Label("Blink frames 32x16"))
        contents += eye_canvas
        contents += row(new Label("Chibi 32x32"))
        contents += chibi_canvas
        contents += row(render_btn, auto_btn)
        contents += row(pick_mouth_btn, pick_eyes_btn)
        contents += mouth_x_panel
        contents += mouth_y_panel
        contents += eye_x_panel
        contents += eye_y_panel
        contents += row(gen_mouth, gen_eyes)
        contents += row(new Label("Transparency Color"), transparent_btn)
        contents += palette_label
        contents += status
        contents += row(export_btn)
    }

    // force a fixed content width so BoxLayout/FlowPanel centering cannot push controls under the scrollbar/border
    private val content_height = content.preferredSize.height
    content.preferredSize = Dimension(300, content_height)

    private val scroller = new ScrollPane(content) {
        verticalScrollBarPolicy = ScrollPane.BarPolicy.AsNeeded
        horizontalScrollBarPolicy = ScrollPane.BarPolicy.Never
        verticalScrollBar.unitIncrement = 64
        verticalScrollBar.blockIncrement = 256
    }
    add(scroller, BorderPanel.Position.Center)

    // Swing's default mouse-wheel step is tiny; every child gets a fast wheel handler
    private def install_fast_wheel(comp: java.awt.Component): Unit =
        comp.addMouseWheelListener(new MouseWheelListener {
            override def mouseWheelMoved(e: MouseWheelEvent): Unit =
                val bar = scroller.verticalScrollBar
                val next = bar.value + e.getWheelRotation * 64
                bar.value = math.max(bar.minimum, math.min(bar.maximum, next))
                e.consume()
        })
        comp match
            case c: java.awt.Container => c.getComponents.foreach(install_fast_wheel)
            case _ => ()

    install_fast_wheel(content.peer)

    update_info()
}
