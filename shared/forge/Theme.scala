package forge

import javafx.scene.paint.Color

/** Source colours of a theme. Everything the stylesheet uses is derived from these in one place. */
case class Palette(light: Boolean, stops: Vector[String], glowTop: String, glowBottom: String,
                   solid: String, text: String, soft: String, muted: String, code: String, flat: Boolean = false,
                   syntax: Map[String, String] = Map.empty)

object Theme:
  val palettes: Map[String,Palette] = Map(
    "Light" -> Palette(true,Vector("#d6d5ff","#99a7e6","#aab5ef","#d9d6ff"),"#fdcde9","#6c75c1",
      "#e6e8ff","#161d42","#242d55","#38436c","#2a3456"),
    "Graphite" -> Palette(false,Vector("#8368aa","#434977","#282e54","#435fa7"),"#8ea4ff","#ffbad7",
      "#2b3150","#f7f7ff","#e0e4ff","#c6cbe6","#20263f"),
    "Ocean" -> Palette(false,Vector("#2b6d8c","#173a52","#0d1f2e","#1f5f7c"),"#7fd6ff","#5fe0d0",
      "#152a3a","#ecf4f8","#cfe0ea","#aec6d3","#0c1a26"),
    "Rose" -> Palette(false,Vector("#96587f","#54304a","#2a1c2f","#7c4467"),"#ffb3d6","#ffc9a8",
      "#38253a","#fbf0f6","#ecd6e3","#d6bccb","#241826"),
    "Forest" -> Palette(false,Vector("#3f7f6d","#214840","#122724","#2f6a59"),"#a8f0cf","#d9f0a0",
      "#1c3730","#eef9f3","#cfe5da","#b0cbbf","#0f211d"),
    "Contrast" -> Palette(false,Vector.fill(4)("#080b0c"),"#080b0c","#080b0c",
      "#0c1011","#ffffff","#eef4f0","#d2ddd7","#050708",flat = true)
  )
  val accents: Vector[(String,String)] = Vector("Violet" -> "#9b8afb","Blue" -> "#7aa2ff","Lime" -> "#c6f45d",
    "Mint" -> "#7ee0bd","Cyan" -> "#67e8f9","Rose" -> "#f39ab7","Amber" -> "#fbbf24","Orange" -> "#f4a261")

  def custom(t: ThemeDefinition): Palette =
    val bg = Color.web(t.background)
    val light = t.base == "light"
    val far = if light then bg.interpolate(Color.WHITE,.35) else bg.interpolate(Color.BLACK,.35)
    val near = bg.interpolate(Color.web(t.accent),.22)
    Palette(light,Vector(near,bg,far,near).map(hex),t.accent,t.accent,t.panel,t.text,
      hex(Color.web(t.text).interpolate(Color.web(t.muted),.24)),t.muted,t.codeBackground,syntax = t.code)

  def hex(c: Color): String =
    def b(v: Double) = (v * 255).round.toInt
    f"#${b(c.getRed)}%02x${b(c.getGreen)}%02x${b(c.getBlue)}%02x"
  private def css(c: Color): String =
    def b(v: Double) = (v * 255).round.toInt
    String.format(java.util.Locale.ROOT,"rgba(%d,%d,%d,%.3f)",b(c.getRed),b(c.getGreen),b(c.getBlue),c.getOpacity)
  private def alpha(c: Color, a: Double) = Color.color(c.getRed,c.getGreen,c.getBlue,a.max(0).min(1))
  private def mix(from: Double, to: Double, t: Double) = from + (to - from) * t
  def over(top: Color, below: Color): Color =
    val a = top.getOpacity
    Color.color(mix(below.getRed,top.getRed,a),mix(below.getGreen,top.getGreen,a),mix(below.getBlue,top.getBlue,a))
  def luminance(c: Color): Double =
    def f(v: Double) = if v <= .04045 then v / 12.92 else math.pow((v + .055) / 1.055,2.4)
    .2126 * f(c.getRed) + .7152 * f(c.getGreen) + .0722 * f(c.getBlue)
  def contrast(a: Color, b: Color): Double =
    val x = luminance(a); val y = luminance(b)
    (x.max(y) + .05) / (x.min(y) + .05)
  /** Fades a colour towards the grey of equal luminance, so text contrast survives. */
  def fade(c: Color, amount: Double): Color =
    val l = luminance(c)
    val g = if l <= .0031308 then l * 12.92 else 1.055 * math.pow(l,1 / 2.4) - .055
    alpha(c.interpolate(Color.gray(g.max(0).min(1)),1 - amount),c.getOpacity)
  private def readable(c: Color, against: Color, towards: Color, ratio: Double): Color =
    Iterator.tabulate(21)(i => c.interpolate(towards,i / 20.0)).find(contrast(_,against) >= ratio).getOrElse(towards)

  /** Darkens towards a richer tone instead of grey until white text is readable on it. */
  private def deepen(c: Color): Color =
    Iterator.tabulate(41)(i => Color.hsb(c.getHue,(c.getSaturation * (1 + i * .035)).min(1),c.getBrightness * (1 - i * .012)))
      .find(contrast(_,Color.WHITE) >= 4.5).getOrElse(readable(c,Color.WHITE,Color.BLACK,4.5))

  /** glass and strength are 0..1. Zero glass is flat and opaque, zero strength is nearly neutral. */
  final class Tokens(p: Palette, accentHex: String, glassLevel: Double, strengthLevel: Double):
    private val glass = if p.flat then 0.0 else glassLevel.max(0).min(1)
    private val strength = if p.flat then 1.0 else mix(.1,1,strengthLevel.max(0).min(1))
    private def tint(s: String) = fade(Color.web(s),strength)
    private val ink = if p.light then Color.web("#2a3270") else Color.web("#e2e6ff")
    private val raw = p.stops.map(tint)
    private val average = raw.tail.foldLeft(raw.head)((a,b) => a.interpolate(b,.5))
    val solid = tint(p.solid)
    val stops = raw.map(c => average.interpolate(c,mix(.12,1,glass)))
    val panel = alpha(solid,if p.flat then 1 else mix(.94,.24,glass))
    val text = Color.web(p.text)
    val soft = Color.web(p.soft)
    val muted = Color.web(p.muted)
    val code = tint(p.code)
    val accent = fade(Color.web(accentHex),mix(.45,1,strengthLevel.max(0).min(1)))
    private val coolAccent = contrast(accent,Color.WHITE) >= 2.3 && luminance(accent) < .42
    val accentStrong = if coolAccent then deepen(accent) else accent
    val onAccent = if coolAccent then Color.WHITE else Color.web("#14181f")
    val accentText = readable(accent,solid,if p.light then Color.BLACK else Color.WHITE,4.5)
    private def signal(s: String) = readable(Color.web(s),solid,if p.light then Color.BLACK else Color.WHITE,4.5)
    private val codeLight = luminance(code) > .4
    // Colours of a theme stay as they are while they can be read; on a lighter or darker editor they follow it.
    private def own(name: String, ratio: Double): Option[Color] =
      p.syntax.get(name).map(c => readable(Color.web(c),code,if codeLight then Color.BLACK else Color.WHITE,ratio))
    val codeText = own("codeText",4.5).getOrElse(Color.web(if codeLight then "#1b2145" else "#f2f4ff"))
    private def syntax(name: String, dark: String, light: String) =
      own(name,if name == "comment" then 2.2 else 3).getOrElse(Color.web(if codeLight then light else dark))

    val variables: String =
      val border = if p.flat then .42 else mix(.16,.22,glass)
      val values = Vector(
        "bg" -> average, "panel" -> panel, "panel-solid" -> solid,
        "raised" -> alpha(if p.light then Color.WHITE else ink,if p.light then mix(.55,.34,glass) else mix(.05,.13,glass)),
        "control" -> alpha(if p.light then Color.WHITE else ink,if p.light then .42 else if p.flat then .12 else .10),
        "control-hover" -> alpha(if p.light then tint("#5f72dc") else ink,if p.light then .18 else .20),
        "selection" -> alpha(accent,if p.light then .34 else .32),
        "border" -> alpha(ink,border), "border-strong" -> alpha(ink,border + .16),
        "highlight" -> alpha(Color.WHITE,if p.flat then 0 else glass * (if p.light then .75 else .34)),
        "shadow" -> alpha(if p.light then tint("#2a3270") else Color.BLACK,if p.flat then 0 else glass * (if p.light then .26 else .42)),
        "popup-shadow" -> Color.color(0,0,0,.30),
        "text" -> text, "text-soft" -> soft, "muted" -> muted,
        "console" -> alpha(if p.light then Color.WHITE else Color.web("#0c1229"),if p.light then .28 else .34),
        "code-bg" -> code, "code-gutter" -> Color.color(code.getRed,code.getGreen,code.getBlue), "code-text" -> codeText, "code-muted" -> alpha(codeText,.58), "code-line" -> alpha(codeText,.05),
        "syn-keyword" -> syntax("keyword","#e59aff","#8a2fb0"), "syn-number" -> syntax("number","#b8adff","#5a45c8"),
        "syn-type" -> syntax("type","#7edaff","#0b6a94"), "syn-call" -> syntax("call","#76f2ce","#0b6e54"),
        "syn-string" -> syntax("string","#ffde81","#8a5a00"), "syn-comment" -> syntax("comment","#a2afcf","#5d6684"),
        "accent" -> accent, "accent-strong" -> accentStrong, "on-accent" -> onAccent, "accent-text" -> accentText,
        "success" -> signal("#3fbf7f"), "warning" -> signal("#e0a030"), "danger" -> signal("#f0646e")
      )
      values.map((k,c) => s"-forge-$k: ${css(c)};").mkString(" ")

    def style(fontSize: String): String =
      def glow(c: String, a: Double) = css(alpha(tint(c),a * glass))
      val background = s"linear-gradient(to bottom right,${css(stops(0))},${css(stops(1))} 33%,${css(stops(2))} 62%,${css(stops(3))})," +
        s"radial-gradient(center 92% 0%,radius 44%,${glow(p.glowTop,if p.light then .75 else .42)},transparent)," +
        s"radial-gradient(center 6% 92%,radius 46%,${glow(p.glowBottom,if p.light then .36 else .38)},transparent)"
      variables + s" -fx-background-color: $background; -fx-font-size: ${fontSize}px;"
