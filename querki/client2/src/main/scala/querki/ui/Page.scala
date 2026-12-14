package querki.ui

import cats.effect.{IO, Resource}
import fs2.dom.HtmlElement

/**
 * A page of the new client.
 *
 * This lives in core, and is all that core code knows about a page. A lazily-loaded feature implements it in its own
 * package, and core only ever calls it through this trait. If core referred to the feature's class directly, the
 * linker would pull that class back into the main chunk (see planning/newclient/12-module-splitting.md).
 */
trait Page {
  def render: Resource[IO, HtmlElement[IO]]
}
