package querki.ui

import calico.html.io.{*, given}
import cats.effect.{IO, Resource}
import fs2.concurrent.SignallingRef
import fs2.dom.HtmlElement
import querki.ui.TestHooks.testId

/**
 * The new client's top-level component. For phase 1 this is a skeleton: a hello page, plus a button that loads the
 * stub admin page lazily, to prove the code-splitting machinery.
 */
object App {

  private enum View {
    case Home
    case Showing(page: Page)
    case LoadFailed(error: ChunkLoadFailed)
  }

  def apply(features: Features): Resource[IO, HtmlElement[IO]] =
    SignallingRef[IO].of[View](View.Home).toResource.flatMap { view =>
      div(
        cls := List("container"),
        testId("app"),
        h1("Querki"),
        p("This is the skeleton of the new Querki client."),
        button(
          cls := List("btn", "btn-default"),
          testId("load-admin"),
          "Load the admin page",
          onClick --> (_.foreach(_ => loadAdmin(features, view)))
        ),
        div(testId("panel"), view.map(render))
      )
    }

  private def loadAdmin(
    features: Features,
    view: SignallingRef[IO, View]
  ): IO[Unit] =
    features.adminPage
      .flatMap(page => view.set(View.Showing(page)))
      .recoverWith { case e: ChunkLoadFailed => view.set(View.LoadFailed(e)) }

  // TODO (phase 2.4): a failed chunk load means the client is stale, so it should go through the same full-reload
  // handler as a 412 from the API. For now it just says so.
  private def render(v: View): Resource[IO, HtmlElement[IO]] = v match {
    case View.Home          => div("")
    case View.Showing(page) => page.render
    case View.LoadFailed(e) =>
      div(
        cls := List("alert", "alert-danger"),
        testId("load-failed"),
        p(e.getMessage),
        p("Querki may have been updated since this page was loaded. Reloading the page should fix this.")
      )
  }

}
