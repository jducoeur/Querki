package querki.ui.admin

import calico.html.io.{*, given}
import cats.effect.{IO, Resource}
import fs2.dom.HtmlElement
import querki.ui.Page
import querki.ui.TestHooks.testId

/**
 * A stub admin page. It exists to prove the lazy-loading machinery end to end: it's only reachable through
 * `Features.adminPage`, so the linker puts it in a separate chunk.
 */
object AdminPage extends Page {

  def render: Resource[IO, HtmlElement[IO]] =
    div(
      testId("admin-page"),
      h2("Admin"),
      p("This page was loaded on demand, from its own chunk.")
    )
}
