package studio

import javafx.application.Application
import javafx.stage.Stage

object Main:
  def main(args: Array[String]): Unit = Application.launch(classOf[StudioApp], args*)

final class StudioApp extends Application:
  private var window = Option.empty[StudioWindow]
  override def start(stage: Stage): Unit =
    val created = StudioWindow(stage)
    window = Some(created)
    created.show()
  override def stop(): Unit = window.foreach(_.close())
