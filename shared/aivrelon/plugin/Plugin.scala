package aivrelon.plugin

import java.nio.file.Path
import java.util.concurrent.CompletableFuture
import java.util.function.Consumer
import javafx.scene.Node
import javafx.scene.control.MenuItem
import javafx.scene.layout.BorderPane
import javafx.stage.Stage
import org.fxmisc.richtext.CodeArea

/** A plugin with full access. The class named in plugin.json implements it and has a constructor without parameters.
  * Both methods run on the JavaFX thread, so they must be quick: long work belongs in a thread of its own.
  */
trait Plugin:
  def start(context: PluginContext): Unit
  /** Everything added through the context is removed without your help. Undo here only what you changed directly. */
  def stop(): Unit = ()

/** What the editor shows at one moment. */
trait EditorState:
  /** Path inside the project, or "" when no file is open. */
  def file: String
  def language: String
  def text: String
  def selection: String
  /** Line of the cursor, from 1. */
  def line: Int
  /** Folder of the project, or null when none is open. */
  def project: Path

/** The way into aivrelon. Use it on the JavaFX thread. Every method that adds something returns a Runnable that removes it again. */
trait PluginContext:
  // Add to the window

  /** A panel at the left with a button of its own. */
  def addPanel(id: String, title: String, content: Node): Runnable
  /** Brings a panel of this plugin forward. */
  def showPanel(id: String): Unit
  /** Covers the editor, for example with an editor of your own. */
  def showInEditor(content: Node): Runnable
  def addToolbarItem(item: Node): Runnable
  def addStatusItem(item: Node): Runnable
  def addMenuItem(item: MenuItem): Runnable
  /** Rules in JavaFX CSS. Colours of the current theme have names like -forge-accent and -forge-text. */
  def addStyle(css: String): Runnable
  /** Colours files with this extension. Keys are regular expressions, values one of keyword, string, comment, number, type-name and call. The first match wins. */
  def addSyntax(extension: String, rules: java.util.LinkedHashMap[String, String]): Runnable

  // Listen

  /** Runs when the user chooses the command with this id from plugin.json. */
  def onCommand(id: String, action: Runnable): Runnable
  /** opened, changed, saved or selection. */
  def onEvent(name: String, action: Consumer[EditorState]): Runnable
  /** Runs when the plugin stops, after its own stop(). */
  def onStop(action: Runnable): Unit

  // Work with files

  def current: EditorState
  def files: java.util.List[String]
  def read(file: String): String
  def open(file: String, line: Int): Unit
  /** Replaces the text of the open file. The user can undo it. */
  def replaceText(text: String): Unit
  def replaceSelection(text: String): Unit
  /** Saves the changed files after asking the user; false when the user refused. Call it before reading or writing files yourself. */
  def saveAll(): Boolean
  /** Call it after writing files of the project yourself: the open ones are read again from the disk. */
  def filesChanged(): Unit

  // Other

  def message(text: String): Unit
  def log(text: String): Unit
  /** Starts a program in the project folder. Its output is in Services. */
  def run(command: java.util.List[String]): Unit
  /** Asks the user's AI. The answer arrives on the JavaFX thread. */
  def ask(text: String): CompletableFuture[String]
  /** Folder of the installed plugin. It is replaced with every update, so keep nothing of your own there. */
  def folder: Path

  // Direct access. What you change here you undo yourself in stop().

  def stage: Stage
  def root: BorderPane
  def editor: CodeArea
