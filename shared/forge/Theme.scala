package forge

import javafx.scene.paint.Color

/** Source colours of a theme. Everything the stylesheet uses is derived from these in one place. */
case class Palette(
  light: Boolean,
  stops: Vector[String],
  glowTop: String,
  glowBottom: String,
  solid: String,
  text: String,
  soft: String,
  muted: String,
  code: String,
  flat: Boolean = false,
  syntax: Map[String, String] = Map.empty,
  prism: Boolean = false,
  accent: Option[String] = None
)

object Theme:
  /** Prism: calm opaque panels for reading, glass only on the bars around them. */
  private def prismPalette(
    light: Boolean,
    shell: String,
    glow: String,
    panel: String,
    text: String,
    soft: String,
    muted: String,
    code: String,
    accent: String,
    syntax: Map[String, String]
  ) =
    Palette(
      light,
      Vector.fill(4)(shell),
      glow,
      shell,
      panel,
      text,
      soft,
      muted,
      code,
      syntax = syntax,
      prism = true,
      accent = Some(accent)
    )

  val palettes: Map[String, Palette] = Map(
    "Prism" -> prismPalette(
      false,
      "#181523",
      "#8a5fc4",
      "#211d30",
      "#eae5f5",
      "#d3cce2",
      "#a19aaf",
      "#171520",
      "#b6a0fa",
      Map(
        "keyword" -> "#b6a0fa",
        "string" -> "#73d39a",
        "type" -> "#8fc7fb",
        "call" -> "#8fc7fb",
        "number" -> "#efbe79",
        "comment" -> "#a19aaf"
      )
    ),
    "Prism Light" -> prismPalette(
      true,
      "#e9e5f1",
      "#b7a4ee",
      "#f0edf5",
      "#2b2538",
      "#474056",
      "#6c637a",
      "#f9f8fb",
      "#6850bb",
      Map(
        "keyword" -> "#6850bb",
        "string" -> "#1e7049",
        "type" -> "#286ca6",
        "call" -> "#286ca6",
        "number" -> "#8f590f",
        "comment" -> "#726980"
      )
    ),
    "Light" -> Palette(
      true,
      Vector("#d6d5ff", "#99a7e6", "#aab5ef", "#d9d6ff"),
      "#fdcde9",
      "#6c75c1",
      "#e6e8ff",
      "#161d42",
      "#242d55",
      "#38436c",
      "#2a3456"
    ),
    "Graphite" -> Palette(
      false,
      Vector("#8368aa", "#434977", "#282e54", "#435fa7"),
      "#8ea4ff",
      "#ffbad7",
      "#2b3150",
      "#f7f7ff",
      "#e0e4ff",
      "#c6cbe6",
      "#20263f"
    ),
    "Ocean" -> Palette(
      false,
      Vector("#2b6d8c", "#173a52", "#0d1f2e", "#1f5f7c"),
      "#7fd6ff",
      "#5fe0d0",
      "#152a3a",
      "#ecf4f8",
      "#cfe0ea",
      "#aec6d3",
      "#0c1a26"
    ),
    "Rose" -> Palette(
      false,
      Vector("#96587f", "#54304a", "#2a1c2f", "#7c4467"),
      "#ffb3d6",
      "#ffc9a8",
      "#38253a",
      "#fbf0f6",
      "#ecd6e3",
      "#d6bccb",
      "#241826"
    ),
    "Forest" -> Palette(
      false,
      Vector("#3f7f6d", "#214840", "#122724", "#2f6a59"),
      "#a8f0cf",
      "#d9f0a0",
      "#1c3730",
      "#eef9f3",
      "#cfe5da",
      "#b0cbbf",
      "#0f211d"
    ),
    "Contrast" -> Palette(
      false,
      Vector.fill(4)("#080b0c"),
      "#080b0c",
      "#080b0c",
      "#0c1011",
      "#ffffff",
      "#eef4f0",
      "#d2ddd7",
      "#050708",
      flat = true
    )
  )
  val accents: Vector[(String, String)] = Vector(
    "Violet" -> "#9b8afb",
    "Blue" -> "#7aa2ff",
    "Lime" -> "#c6f45d",
    "Mint" -> "#7ee0bd",
    "Cyan" -> "#67e8f9",
    "Rose" -> "#f39ab7",
    "Amber" -> "#fbbf24",
    "Orange" -> "#f4a261"
  )

  def custom(t: ThemeDefinition): Palette =
    val bg = Color.web(t.background)
    val light = t.base == "light"
    val far = if light then bg.interpolate(Color.WHITE, .35) else bg.interpolate(Color.BLACK, .35)
    val near = bg.interpolate(Color.web(t.accent), .22)
    Palette(
      light,
      Vector(near, bg, far, near).map(hex),
      t.accent,
      t.accent,
      t.panel,
      t.text,
      hex(Color.web(t.text).interpolate(Color.web(t.muted), .24)),
      t.muted,
      t.codeBackground,
      syntax = t.code
    )

  def hex(c: Color): String =
    def b(v: Double) = (v * 255).round.toInt
    f"#${b(c.getRed)}%02x${b(c.getGreen)}%02x${b(c.getBlue)}%02x"
  private def css(c: Color): String =
    def b(v: Double) = (v * 255).round.toInt
    String.format(java.util.Locale.ROOT, "rgba(%d,%d,%d,%.3f)", b(c.getRed), b(c.getGreen), b(c.getBlue), c.getOpacity)
  private def alpha(c: Color, a: Double) = Color.color(c.getRed, c.getGreen, c.getBlue, a.max(0).min(1))
  private def mix(from: Double, to: Double, t: Double) = from + (to - from) * t
  def over(top: Color, below: Color): Color =
    val a = top.getOpacity
    Color.color(
      mix(below.getRed, top.getRed, a),
      mix(below.getGreen, top.getGreen, a),
      mix(below.getBlue, top.getBlue, a)
    )
  def luminance(c: Color): Double =
    def f(v: Double) = if v <= .04045 then v / 12.92 else math.pow((v + .055) / 1.055, 2.4)
    .2126 * f(c.getRed) + .7152 * f(c.getGreen) + .0722 * f(c.getBlue)
  def contrast(a: Color, b: Color): Double =
    val x = luminance(a); val y = luminance(b)
    (x.max(y) + .05) / (x.min(y) + .05)

  /** Fades a colour towards the grey of equal luminance, so text contrast survives. */
  def fade(c: Color, amount: Double): Color =
    val l = luminance(c)
    val g = if l <= .0031308 then l * 12.92 else 1.055 * math.pow(l, 1 / 2.4) - .055
    alpha(c.interpolate(Color.gray(g.max(0).min(1)), 1 - amount), c.getOpacity)
  private def readable(c: Color, against: Color, towards: Color, ratio: Double): Color =
    readableOn(c, Vector(against), towards, ratio)

  /** The colour moved towards `towards` until it can be read on every one of the surfaces. */
  private def readableOn(c: Color, surfaces: Vector[Color], towards: Color, ratio: Double): Color =
    Iterator.tabulate(21)(i => c.interpolate(towards, i / 20.0)).find(made =>
      surfaces.forall(contrast(made, _) >= ratio)
    ).getOrElse(towards)

  /** Darkens towards a richer tone instead of grey until white text is readable on it. */
  private def deepen(c: Color): Color =
    Iterator.tabulate(41)(i =>
      Color.hsb(c.getHue, (c.getSaturation * (1 + i * .035)).min(1), c.getBrightness * (1 - i * .012))
    )
      .find(contrast(_, Color.WHITE) >= 4.5).getOrElse(readable(c, Color.WHITE, Color.BLACK, 4.5))

  /** glass and strength are 0..1. Zero glass is flat and opaque, zero strength is nearly neutral. */
  final class Tokens(p: Palette, accentHex: String, glassLevel: Double, strengthLevel: Double):
    private val glass = if p.flat then 0.0 else glassLevel.max(0).min(1)
    private val strength = if p.flat then 1.0 else mix(.1, 1, strengthLevel.max(0).min(1))
    private def tint(s: String) = fade(Color.web(s), strength)
    private val ink = if p.light then Color.web("#2a3270") else Color.web("#e2e6ff")
    private val raw = p.stops.map(tint)
    private val average = raw.tail.foldLeft(raw.head)((a, b) => a.interpolate(b, .5))
    val solid = tint(p.solid)
    val stops = raw.map(c => average.interpolate(c, mix(.12, 1, glass)))
    val panel = alpha(solid, if p.flat then 1 else if p.prism then mix(1, .94, glass) else mix(.94, .24, glass))

    /** The violet of the Prism glass and lines. */
    private val prismLine = Color.web(if p.light then "#6850bb" else "#b6a0fa")
    val text = Color.web(p.text)
    private val softGiven = Color.web(p.soft)
    val muted = Color.web(p.muted)
    val code = tint(p.code)
    val accent = fade(Color.web(accentHex), mix(.45, 1, strengthLevel.max(0).min(1)))
    private val coolAccent = contrast(accent, Color.WHITE) >= 2.3 && luminance(accent) < .42
    val accentStrong = if coolAccent then deepen(accent) else accent
    val onAccent = if coolAccent then Color.WHITE else Color.web("#14181f")

    /** What a panel looks like where the window's colours shine through it, and the solid panel. Text that stands on
      * panels must be read on all of them: a link measured 2.7:1 on the glass of a light window (aivrelon-137).
      */
    private def glow(c: String, a: Double) = alpha(tint(c), a * glass)

    /** The glow of the lower corner, where the links at the foot of a window stand. It is as strong as the theme wants
      * while text keeps 4.5:1 on it; dark themes with much glass made it a middle tone where no colour of text could be
      * read (aivrelon-137: the links there measured 3.1:1 in the window).
      */
    private[forge] val bottomGlow =
      val wanted = if p.light then .36 else .38
      Iterator.tabulate(21)(i => glow(p.glowBottom, wanted * (1 - i / 20.0)))
        .find(made => stops.forall(stop => contrast(text, over(made, stop)) >= 4.5))
        .getOrElse(glow(p.glowBottom, 0))

    /** The window itself: its gradient, and the glow of its lower corner over it. The glow at the top is behind the
      * title, not behind links.
      */
    val backgrounds: Vector[Color] = stops.flatMap(stop => Vector(stop, over(bottomGlow, stop)))

    /** Where links stand. The bare window of a dark theme is a middle tone at full glass with no strength (4.4:1 for
      * its own text), so there links are made for the panels and the window as before; see done.md of aivrelon-137.
      */
    val surfaces: Vector[Color] =
      ((if p.light then backgrounds else Vector.empty) ++ backgrounds.map(over(panel, _))) :+ solid

    /** Panels as text stands on them: over every part of the window, and solid. */
    private val sides: Vector[Color] = backgrounds.map(over(panel, _)) :+ solid

    /** The quieter words of lists and labels, kept at 4.5:1 on the panels (one theme gave 4.48). */
    val soft = readableOn(softGiven, sides, if p.light then Color.BLACK else Color.WHITE, 4.5)

    /** The chosen row. On a dark theme the accent made the row a middle tone, and its light text measured 3.1:1; there
      * the row takes the deep tone of the accent, and on every theme it is as strong as text keeps 4.5:1 on it
      * (aivrelon-137, seen in Settings in the window).
      */
    val selection =
      val base = if p.light then accent else deepen(accent)
      val wanted = if p.prism then (if p.light then .20 else .24) else if p.light then .34 else .32
      Iterator.tabulate(21)(i => alpha(base, wanted * (1 - i / 20.0)))
        .find(made => sides.forall(side => contrast(text, over(made, side)) >= 4.5))
        .getOrElse(alpha(base, 0))
    private val ends = if p.light then Color.BLACK else Color.WHITE
    val accentText = readableOn(accent, surfaces, ends, 4.5)

    /** The terminal draws on the console, a veil over the panels: its text is made for that, not for the editor. */
    val console = alpha(if p.light then Color.WHITE else Color.web("#0c1229"), if p.light then .28 else .34)
    val consoleSurfaces: Vector[Color] = surfaces.map(over(console, _))
    val consoleText = readableOn(text, consoleSurfaces, ends, 4.5)

    /** A little more than 4.5:1, because the stylesheet rounds the colour. */
    private def signal(s: String) = readableOn(Color.web(s), surfaces, ends, 4.6)
    private val codeLight = luminance(code) > .4
    // Colours of a theme stay as they are while they can be read; on a lighter or darker editor they follow it.
    private def own(name: String, ratio: Double): Option[Color] =
      p.syntax.get(name).map(c => readable(Color.web(c), code, if codeLight then Color.BLACK else Color.WHITE, ratio))
    val codeText = own("codeText", 4.5).getOrElse(Color.web(if codeLight then "#1b2145" else "#f2f4ff"))
    private def syntax(name: String, dark: String, light: String) =
      own(name, if name == "comment" then 2.2 else 3).getOrElse(Color.web(if codeLight then light else dark))

    val variables: String =
      val border = if p.flat then .42 else mix(.16, .22, glass)
      val values = Vector(
        "bg" -> average,
        "panel" -> panel,
        "panel-solid" -> solid,
        "raised" ->
          (if p.prism then alpha(prismLine, if p.light then mix(.06, .10, glass) else mix(.08, .13, glass))
           else
             alpha(
               if p.light then Color.WHITE else ink,
               if p.light then mix(.55, .34, glass) else mix(.05, .13, glass)
             )),
        "control" -> alpha(if p.light then Color.WHITE else ink, if p.light then .42 else if p.flat then .12 else .10),
        "control-hover" -> alpha(if p.light then tint("#5f72dc") else ink, if p.light then .18 else .20),
        "selection" -> selection,
        "border" -> (if p.prism then alpha(prismLine, .26) else alpha(ink, border)),
        "border-strong" -> (if p.prism then alpha(prismLine, .48) else alpha(ink, border + .16)),
        "highlight" -> alpha(Color.WHITE, if p.flat then 0 else glass * (if p.light then .75 else .34)),
        "shadow" -> alpha(
          if p.light then tint("#2a3270") else Color.BLACK,
          if p.flat then 0 else glass * (if p.light then .26 else .42)
        ),
        "popup-shadow" -> Color.color(0, 0, 0, .30),
        "text" -> text,
        "text-soft" -> soft,
        "muted" -> muted,
        "console" -> console,
        "console-text" -> consoleText,
        "code-bg" -> code,
        "code-gutter" -> Color.color(code.getRed, code.getGreen, code.getBlue),
        "code-text" -> codeText,
        "code-muted" -> alpha(codeText, .58),
        "code-line" -> alpha(codeText, .05),
        "syn-keyword" -> syntax("keyword", "#e59aff", "#8a2fb0"),
        "syn-number" -> syntax("number", "#b8adff", "#5a45c8"),
        "syn-type" -> syntax("type", "#7edaff", "#0b6a94"),
        "syn-call" -> syntax("call", "#76f2ce", "#0b6e54"),
        "syn-string" -> syntax("string", "#ffde81", "#8a5a00"),
        "syn-comment" -> syntax("comment", "#a2afcf", "#5d6684"),
        "accent" -> accent,
        "accent-strong" -> accentStrong,
        "on-accent" -> onAccent,
        "accent-text" -> accentText,
        "success" -> signal("#3fbf7f"),
        "warning" -> signal("#e0a030"),
        "danger" -> signal("#f0646e")
      )
      values.map((k, c) => s"-forge-$k: ${css(c)};").mkString(" ")

    def style(fontSize: String): String =
      def glow(c: String, a: Double) = css(this.glow(c, a))
      val background =
        s"linear-gradient(to bottom right,${css(stops(0))},${css(stops(1))} 33%,${css(stops(2))} 62%,${css(stops(3))})," +
          s"radial-gradient(center 92% 0%,radius 44%,${glow(p.glowTop, if p.light then .75 else .42)},transparent)," +
          s"radial-gradient(center 6% 92%,radius 46%,${css(bottomGlow)},transparent)"
      variables + s" -fx-background-color: $background; -fx-font-size: ${fontSize}px;"
