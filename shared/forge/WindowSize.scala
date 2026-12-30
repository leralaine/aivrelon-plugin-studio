package forge

/** Sizes of windows for the screen they open on: screens go from 1024 by 600 (or a 1920 by 1080 screen scaled to 150%,
  * which leaves about 1280 by 680) to 21:9 screens of 3440 by 1440. The numbers are of the screen's visible part.
  */
private[forge] object WindowSize:
  /** The least size of the main window: never larger than the screen, or the window would hang off it. */
  def least(screenWidth: Double, screenHeight: Double, linux: Boolean): (Double, Double) =
    ((if linux then 800.0 else 1100.0).min(screenWidth), 700.0.min(screenHeight))

  /** The first size of the main window: most of the screen, leaving the desktop seen around it, at least the least. */
  def first(screenWidth: Double, screenHeight: Double, linux: Boolean): (Double, Double) =
    val (leastWidth, leastHeight) = least(screenWidth, screenHeight, linux)
    val width = (screenWidth * 0.8).max(1450).min(screenWidth - 40)
    val height = (screenHeight * 0.85).max(920).min(screenHeight - 38)
    (width.max(leastWidth).min(screenWidth), height.max(leastHeight).min(screenHeight))

  /** A window of settings or of a tool: the size it asks for, as far as the screen holds it. */
  def dialog(width: Double, height: Double, screenWidth: Double, screenHeight: Double): (Double, Double) =
    (width.min(screenWidth - 40), height.min(screenHeight - 80))
