package forge

import javafx.scene.input.{KeyCharacterCombination, KeyCodeCombination, KeyCombination}
import scala.util.Try

/** How a plugin writes the keys of a command. It knows nothing of the menus, so Plugin Studio can check keys too; which
  * keys are already taken is known to `ActivePlugins`.
  */
object PluginShortcut:
  /** The same keys give the same value, however they were written. */
  def normal(keys: KeyCombination): (String, Set[String]) =
    val main = keys match
      case code: KeyCodeCombination      => code.getCode.getName
      case char: KeyCharacterCombination => char.getCharacter
      case other                         => other.getName
    val down = KeyCombination.ModifierValue.DOWN
    val held = Vector(
      "shift" -> keys.getShift,
      "alt" -> keys.getAlt,
      "ctrl" -> keys.getControl,
      "meta" -> keys.getMeta,
      (if PlatformTools.mac then "meta" else "ctrl") -> keys.getShortcut
    ).collect { case (name, `down`) => name }.toSet
    (main.toUpperCase, held)

  /** Shift alone would take a capital letter away from typing. */
  def valid(text: String): Boolean = text.contains("+") && Try(KeyCombination.valueOf(text)).toOption.exists { keys =>
    val function = keys match
      case code: KeyCodeCombination => code.getCode.isFunctionKey
      case _                        => false
    function || normal(keys)._2.exists(_ != "shift")
  }
