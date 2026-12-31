package FECharMaker

import java.awt.{BorderLayout, Color, Dimension, GridBagConstraints, GridBagLayout, GridLayout, Insets, FlowLayout}
import java.io.File
import javax.imageio.ImageIO
import javax.swing.{BorderFactory, JButton, JComponent, JLabel, JPanel, JScrollPane, ScrollPaneConstants}
import javax.swing.border.EmptyBorder
import javax.swing.{AbstractAction, KeyStroke}
import java.awt.event.{ActionEvent, MouseAdapter, MouseEvent, MouseWheelEvent}
import java.awt.image.BufferedImage
import javax.swing.ImageIcon
import scala.collection.mutable
import FECharMaker.Toolbox.ImageSelector

object PreviewSelector {

    def colorize_image(img: BufferedImage, pp: PixelParser.Type, palette: PaletteSnapshot, back_image: Option[BufferedImage]=None): BufferedImage =
        val ret = ImageOps.blank(img.getWidth(), img.getHeight())
        def write_img( from: BufferedImage ): Unit =
            for
                x <- 0 until from.getWidth()
                y <- 0 until from.getHeight()
                current = Color( from.getRGB(x,y), true )
                if current.getAlpha() != 0
                p = PixelParser( current, pp, GameColors.DEFAULT_BORDER_COLOR, palette ).getRGB()
            do  ret.setRGB(x, y, p)

        if(back_image.nonEmpty) write_img( back_image.get )
        write_img( img )
        ret

    private var selector: ImageSelector = null
    private var active_glass: JPanel = null
    private var previous_glass: JComponent = null

    private def preview_icon(src: File, palette: PaletteSnapshot, pp: PixelParser.Type): ImageIcon =
        val back_search = src.getName().replace(".png", "b.png")
        val img = colorize_image(
            ImageIO.read(src),
            pp,
            palette,
            Resources.list.find(f => f.getName() == back_search).map(ImageIO.read)
        )
        ImageIcon(img)

    def close(): Unit =
        if active_glass != null then
            val root = FireEmblemCharacterCreator.peer.getRootPane
            active_glass.setVisible(false)
            root.setGlassPane(previous_glass)
            active_glass = null
            previous_glass = null
            root.revalidate()
            root.repaint()

    private def show_overlay(sel: ImageSelector): Unit =
        close()
        selector = sel
        val root = FireEmblemCharacterCreator.peer.getRootPane
        previous_glass = root.getGlassPane.asInstanceOf[JComponent]

        val palette = FireEmblemCharacterCreator.palette_snapshot
        val icons = sel.files.zipWithIndex.map((f, i) => (i, f, preview_icon(f, palette, sel.pixel_parser)))
        val max_w = if icons.isEmpty then 64 else icons.map(_._3.getIconWidth()).max
        val max_h = if icons.isEmpty then 64 else icons.map(_._3.getIconHeight()).max

        val columns = 5
        val grid = new JPanel(new GridLayout(0, columns, 8, 8))
        grid.setOpaque(false)
        for (idx, file, icon) <- icons do
            val btn = new JButton(icon)
            btn.setMargin(Insets(0, 0, 0, 0))
            btn.setBorder(BorderFactory.createEmptyBorder(4, 4, 4, 4))
            btn.setContentAreaFilled(false)
            btn.setFocusPainted(false)
            btn.setToolTipText(file.getName)
            btn.setPreferredSize(Dimension(max_w + 8, max_h + 8))
            btn.addActionListener(_ => {
                close()
                sel.set_by_index(idx)
            })
            grid.add(btn)

        val scroll = new JScrollPane(grid)
        scroll.setVerticalScrollBarPolicy(ScrollPaneConstants.VERTICAL_SCROLLBAR_AS_NEEDED)
        scroll.setHorizontalScrollBarPolicy(ScrollPaneConstants.HORIZONTAL_SCROLLBAR_NEVER)
        scroll.getVerticalScrollBar.setUnitIncrement(max_h / 2 max 16)
        scroll.setBorder(BorderFactory.createLineBorder(Color.GRAY))

        val title = new JLabel(s"Select ${sel.label_text}  (${sel.files.length})")
        title.setFont(title.getFont.deriveFont(java.awt.Font.BOLD, 14f))
        val hint = new JLabel("Click a preview to select; Esc closes")
        val header = new JPanel(new BorderLayout())
        header.setOpaque(false)
        header.add(title, BorderLayout.WEST)
        header.add(hint, BorderLayout.EAST)

        val close_btn = new JButton("Close")
        close_btn.addActionListener(_ => close())
        val footer = new JPanel(new FlowLayout(FlowLayout.RIGHT, 0, 0))
        footer.setOpaque(false)
        footer.add(close_btn)

        val inner = new JPanel(new BorderLayout(8, 8))
        inner.setOpaque(true)
        inner.setBackground(new Color(238, 238, 238))
        inner.setBorder(BorderFactory.createCompoundBorder(
            BorderFactory.createLineBorder(new Color(50, 50, 50), 2),
            new EmptyBorder(10, 10, 10, 10)
        ))
        inner.add(header, BorderLayout.NORTH)
        inner.add(scroll, BorderLayout.CENTER)
        inner.add(footer, BorderLayout.SOUTH)

        val popup_w = math.min(math.max(460, columns * (max_w + 8) + 42), math.max(460, root.getWidth - 80))
        val popup_h = math.min(650, math.max(260, root.getHeight - 80))
        inner.setPreferredSize(Dimension(popup_w, popup_h))

        val glass = new JPanel(new GridBagLayout()) {
            setOpaque(false)
            override def paintComponent(g: java.awt.Graphics): Unit =
                g.setColor(new Color(0, 0, 0, 150))
                g.fillRect(0, 0, getWidth, getHeight)
        }
        // a glass pane only receives mouse events where it has listeners; otherwise clicks fall through
        glass.addMouseListener(new MouseAdapter {
            override def mousePressed(e: MouseEvent): Unit = e.consume()
            override def mouseReleased(e: MouseEvent): Unit = e.consume()
            override def mouseClicked(e: MouseEvent): Unit = e.consume()
        })
        glass.addMouseWheelListener((e: MouseWheelEvent) => e.consume())
        glass.add(inner, new GridBagConstraints())
        glass.getInputMap(JComponent.WHEN_IN_FOCUSED_WINDOW).put(KeyStroke.getKeyStroke("ESCAPE"), "close")
        glass.getActionMap().put("close", new AbstractAction {
            def actionPerformed(e: ActionEvent): Unit = close()
        })
        glass.setFocusCycleRoot(true)
        glass.setFocusTraversalPolicy(new java.awt.FocusTraversalPolicy {
            override def getComponentAfter(c: java.awt.Container, a: java.awt.Component) = close_btn
            override def getComponentBefore(c: java.awt.Container, a: java.awt.Component) = close_btn
            override def getFirstComponent(c: java.awt.Container) = close_btn
            override def getLastComponent(c: java.awt.Container) = close_btn
            override def getDefaultComponent(c: java.awt.Container) = close_btn
        })

        active_glass = glass
        root.setGlassPane(glass)
        glass.setVisible(true)
        glass.revalidate()
        close_btn.requestFocusInWindow()

    def populate(sel: ImageSelector): Unit =
        show_overlay(sel)

    def got_click(index: Int): Unit =
        close()
        selector.set_by_index(index)

    def refresh(): Unit =
        if active_glass != null && selector != null then
            populate(selector)
}
