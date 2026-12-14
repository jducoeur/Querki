package querki.ui

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

import calico.syntax.*
import cats.effect.{IO, Resource}
import cats.syntax.all.*
import fs2.dom.HtmlElement
import org.scalajs.dom

@js.native
@JSImport("jsdom", "JSDOM")
private class JsDomInstance(html: String) extends js.Object {
  def window: js.Dynamic = js.native
}

/**
 * A DOM for the tests to run in, on plain Node (planning/newclient/10-testing-strategy.md).
 *
 * Scala.js's JSDOMNodeJSEnv can't run ES modules, and the client is linked as ES modules so that lazy loading works
 * in tests too. So instead the tests run on the ordinary Node env, and install jsdom's `window` and `document` as
 * globals themselves, before anything touches the DOM. Needs `mise run client-npm` once (see package.json).
 */
object JsDom {

  // Idempotent, so that every suite can call it:
  lazy val install: Unit = {
    val jsdom = new JsDomInstance("<!DOCTYPE html><html><head></head><body></body></html>")
    val global = js.Dynamic.global.globalThis
    global.window = jsdom.window
    global.document = jsdom.window.document
    // fs2-dom removes event listeners with an AbortSignal. Node has its own AbortController, but jsdom only accepts
    // signals made by its own, so replace Node's:
    global.AbortController = jsdom.window.AbortController
    global.AbortSignal = jsdom.window.AbortSignal
  }

  /**
   * Mounts a component into a fresh element in the jsdom document, for the lifetime of the Resource, and yields that
   * element for the test to inspect.
   */
  def mount(component: Resource[IO, HtmlElement[IO]]): Resource[IO, dom.HTMLElement] = {
    val root = Resource.make(IO {
      install
      val div = dom.document.createElement("div").asInstanceOf[dom.HTMLElement]
      dom.document.body.appendChild(div)
      div
    })(div => IO(div.remove()))
    root.flatTap(div => component.renderInto(div.asInstanceOf[fs2.dom.Node[IO]]))
  }
}
