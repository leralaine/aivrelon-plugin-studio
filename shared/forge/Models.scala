package forge

import javafx.beans.property.{SimpleBooleanProperty, SimpleStringProperty}
import scala.collection.mutable

enum Language(val title: String, val extension: String, val color: String):
  case Swift extends Language("Swift", "swift", "#f58a6b")
  case Cpp extends Language("C++", "cpp", "#72a7ff")
  case Java extends Language("Java", "java", "#e6b86a")
  case Kotlin extends Language("Kotlin", "kt", "#b89cff")
  case Go extends Language("Go", "go", "#68d5db")
  case Rust extends Language("Rust", "rs", "#e69b69")
  case Python extends Language("Python", "py", "#78b7e8")
  case JavaScript extends Language("JavaScript", "js", "#e8d44d")
  case TypeScript extends Language("TypeScript", "ts", "#5b9fe8")
  case Html extends Language("HTML", "html", "#ef8354")
  case Css extends Language("CSS", "css", "#8f9bff")
  case Json extends Language("JSON", "json", "#9fc67a")

  case Text extends Language("Text", "txt", "#b7bdd9")

object Language:
  private val others = Map("kts" -> Kotlin, "cc" -> Cpp, "cxx" -> Cpp, "h" -> Cpp, "hpp" -> Cpp, "mjs" -> JavaScript, "cjs" -> JavaScript, "jsx" -> JavaScript,
    "mts" -> TypeScript, "cts" -> TypeScript, "tsx" -> TypeScript, "htm" -> Html, "vue" -> Html, "svelte" -> Html, "scss" -> Css, "less" -> Css, "jsonc" -> Json)
  /** The language of an extension without its dot, in small letters. */
  def of(extension: String): Option[Language] = Language.values.find(language => language != Text && language.extension == extension).orElse(others.get(extension))

enum PerformanceMode(val title: String, val subtitle: String):
  case Notepad extends PerformanceMode("Notepad", "Instant launch · essentials only")
  case Balanced extends PerformanceMode("Balanced", "Editor, AI and core tools")
  case Full extends PerformanceMode("Full IDE", "All analyzers and advanced debugging")

case class SourceFile(val name: String, val language: Language, val initialCode: String):
  private val buffer = new StringBuilder(initialCode)
  def code: String = buffer.toString
  def code_=(value: String): Unit =
    buffer.clear()
    buffer.append(value)

case class DbRow(val id: String, val name: String, val status: String, val value: String)
case class Container(val name: String, val image: String, val port: String, var running: Boolean)

/** From how many imports of one package a star is written. */
case class StarLimits(classes: Int = StarLimits.usual, statics: Int = StarLimits.usual)
object StarLimits:
  val usual = 100

final class IdeState:
  val languages: mutable.LinkedHashMap[Language, SimpleBooleanProperty] =
    mutable.LinkedHashMap.from(Language.values.map(l => l -> new SimpleBooleanProperty(true)))
  val databaseEnabled = SimpleBooleanProperty(true)
  val dockerEnabled = SimpleBooleanProperty(true)
  val aiEnabled = SimpleBooleanProperty(true)
  val aiDatabaseAccess = SimpleBooleanProperty(true)
  val aiCodeAccess = SimpleBooleanProperty(true)
  val aiTerminalAccess = SimpleBooleanProperty(true)
  val aiDebugAccess = SimpleBooleanProperty(true)
  val provider = SimpleStringProperty("Kimi")
  val performance = SimpleStringProperty(PerformanceMode.Balanced.title)
  val theme = SimpleStringProperty("System")
  val accent = SimpleStringProperty("Violet")
  val fontSize = SimpleStringProperty("13")
  val glass = javafx.beans.property.SimpleIntegerProperty(75)
  val strength = javafx.beans.property.SimpleIntegerProperty(100)
  /** Of the current theme; every theme keeps its own. */
  val darkness = javafx.beans.property.SimpleIntegerProperty(60)
  val iconVivid = javafx.beans.property.SimpleIntegerProperty(100)
  val iconDepth = javafx.beans.property.SimpleIntegerProperty(0)
  val iconMatchesTheme = SimpleBooleanProperty(true)
  val autoComplete = new SimpleBooleanProperty(true)
  val autoImports = SimpleBooleanProperty(true)
  val foldImports = SimpleBooleanProperty(true)
  /** From how many imports of one package a star is written. */
  val starClasses = javafx.beans.property.SimpleIntegerProperty(StarLimits.usual)
  val starStatics = javafx.beans.property.SimpleIntegerProperty(StarLimits.usual)
  val status = SimpleStringProperty("Ready")

  def mode: PerformanceMode =
    PerformanceMode.values.find(_.title == performance.get()).getOrElse(PerformanceMode.Balanced)

  def languageEnabled(language: Language): Boolean = languages(language).get()

object DemoData:
  val files: Vector[SourceFile] = Vector(
    SourceFile("main.swift", Language.Swift,
      """import Foundation
        |
        |struct BuildProfile {
        |    let name: String
        |    let optimization: Int
        |
        |    func validate() throws {
        |        guard optimization >= 0 else {
        |            fatalError("Invalid optimization level")
        |        }
        |    }
        |}
        |
        |let profile = BuildProfile(name: "release", optimization: 3)
        |try profile.validate()
        |print("aivrelon: \(profile.name) is ready")
        |""".stripMargin),
    SourceFile("engine.cpp", Language.Cpp,
      """#include <iostream>
        |#include <vector>
        |
        |struct Frame {
        |    int index;
        |    double duration;
        |};
        |
        |int main() {
        |    std::vector<Frame> frames{{1, 16.6}, {2, 15.9}};
        |    for (const auto& frame : frames) {
        |        std::cout << "frame " << frame.index << "\\n";
        |    }
        |    return 0;
        |}
        |""".stripMargin),
    SourceFile("Application.java", Language.Java,
      """package aivrelon.demo;
        |
        |import java.util.List;
        |
        |public class Application {
        |    record Service(String name, boolean healthy) {}
        |
        |    public static void main(String[] args) {
        |        var services = List.of(new Service("core", true));
        |        services.forEach(service -> {
        |            if (!service.healthy()) throw new IllegalStateException();
        |            System.out.println(service.name() + " online");
        |        });
        |    }
        |}
        |""".stripMargin),
    SourceFile("ContentView.kt", Language.Kotlin,
      """package aivrelon.demo
        |
        |import androidx.compose.foundation.layout.*
        |import androidx.compose.material3.*
        |import androidx.compose.runtime.*
        |import androidx.compose.ui.Alignment
        |import androidx.compose.ui.Modifier
        |import androidx.compose.ui.unit.dp
        |
        |@OptIn(ExperimentalMaterial3Api::class)
        |@Composable
        |fun ContentView() {
        |    var count by remember { mutableIntStateOf(0) }
        |
        |    Scaffold(
        |        topBar = {
        |            CenterAlignedTopAppBar(
        |                title = { Text("aivrelon") }
        |            )
        |        }
        |    ) { padding ->
        |        Box(
        |            modifier = Modifier
        |                .fillMaxSize()
        |                .padding(padding)
        |                .padding(16.dp),
        |            contentAlignment = Alignment.Center
        |        ) {
        |            FilledTonalButton(onClick = { count++ }) {
        |                Text("Count: $count")
        |            }
        |        }
        |    }
        |}
        |""".stripMargin),
    SourceFile("Pipeline.kt", Language.Kotlin,
      """package aivrelon.demo
        |
        |data class Task(val id: Int, val title: String)
        |
        |fun main() {
        |    val tasks = listOf(Task(1, "Index project"), Task(2, "Run tests"))
        |    tasks.filter { it.id > 0 }
        |        .forEach { println("Running ${it.title}") }
        |}
        |""".stripMargin),
    SourceFile("server.go", Language.Go,
      """package main
        |
        |import (
        |    "fmt"
        |    "net/http"
        |)
        |
        |func main() {
        |    http.HandleFunc("/health", func(w http.ResponseWriter, r *http.Request) {
        |        fmt.Fprintln(w, "ok")
        |    })
        |    fmt.Println("Listening on :8080")
        |    http.ListenAndServe(":8080", nil)
        |}
        |""".stripMargin),
    SourceFile("main.rs", Language.Rust,
      """#[derive(Debug)]
        |struct BuildProfile {
        |    name: String,
        |    optimization: u8,
        |}
        |
        |impl BuildProfile {
        |    fn validate(&self) -> Result<(), String> {
        |        if self.optimization > 3 {
        |            return Err("Invalid optimization level".to_string());
        |        }
        |        Ok(())
        |    }
        |}
        |
        |fn main() {
        |    let profile = BuildProfile { name: "release".into(), optimization: 3 };
        |    match profile.validate() {
        |        Ok(()) => println!("aivrelon: {} is ready", profile.name),
        |        Err(error) => eprintln!("{}", error),
        |    }
        |}
        |""".stripMargin),
    SourceFile("app.py", Language.Python,
      """from fastapi import FastAPI
        |from pydantic import BaseModel
        |
        |app = FastAPI(title="aivrelon API")
        |
        |class BuildProfile(BaseModel):
        |    name: str
        |    optimization: int = 3
        |
        |@app.get("/health")
        |def health() -> dict[str, str]:
        |    return {"status": "ok"}
        |
        |@app.post("/builds")
        |def create_build(profile: BuildProfile) -> dict[str, str | int]:
        |    return {"name": profile.name, "optimization": profile.optimization}
        |""".stripMargin)
  )

  val dbTables: Map[String, Vector[DbRow]] = Map(
    "builds" -> Vector(
      DbRow("1042", "release-macos", "success", "18.4 s"),
      DbRow("1041", "debug-arm64", "success", "9.7 s"),
      DbRow("1040", "test-suite", "running", "4.2 s"),
      DbRow("1039", "release-linux", "failed", "31.1 s")
    ),
    "projects" -> Vector(
      DbRow("01", "forge-core", "active", "Scala"),
      DbRow("02", "runtime-agent", "active", "Kotlin"),
      DbRow("03", "mobile-client", "paused", "Swift")
    ),
    "events" -> Vector(
      DbRow("e-91", "breakpoint.hit", "debug", "main.swift:14"),
      DbRow("e-90", "module.loaded", "info", "database"),
      DbRow("e-89", "build.started", "info", "release")
    )
  )

  val containers: Vector[Container] = Vector(
    Container("forge-postgres", "postgres:18-alpine", "5432 → 5432", true),
    Container("forge-redis", "redis:8-alpine", "6379 → 6379", true),
    Container("forge-collector", "otel/collector:latest", "4318 → 4318", false)
  )
