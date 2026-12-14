package querki.ui

import calico.IOWebApp
import cats.effect.{IO, Resource}
import fs2.dom.HtmlElement

/**
 * The entry point. The server's entry page (views/client2.scala.html) loads this module, and it mounts the app into the
 * page's `<div id="app">`.
 */
object Main extends IOWebApp {
  def render: Resource[IO, HtmlElement[IO]] = App(Features(ChunkLoader.real))
}
