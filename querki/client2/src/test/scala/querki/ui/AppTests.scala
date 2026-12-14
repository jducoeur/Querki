package querki.ui

import scala.concurrent.duration.*
import scala.scalajs.js

import cats.effect.IO
import munit.CatsEffectSuite
import org.scalajs.dom

/**
 * Phase 1's tests: the app mounts and renders, and the lazily-loaded admin page really loads from its own chunk, or
 * fails catchably when the chunk can't be loaded.
 */
class AppTests extends CatsEffectSuite {

  private def byTestId(
    root: dom.Element,
    id: String
  ): Option[dom.HTMLElement] =
    Option(root.querySelector(s"""[data-test-id="$id"]""")).map(_.asInstanceOf[dom.HTMLElement])

  // Polls until the element shows up. Loading a chunk is genuinely asynchronous, so there's nothing more precise to
  // wait on yet; phase 2's scenario harness will replace this with proper readiness signals.
  private def waitFor(
    root: dom.Element,
    id: String,
    tries: Int = 200
  ): IO[dom.HTMLElement] =
    IO(byTestId(root, id)).flatMap {
      case Some(e)           => IO.pure(e)
      case None if tries > 0 => IO.sleep(10.millis) >> waitFor(root, id, tries - 1)
      case None => IO.raiseError(new AssertionError(s"Never found [data-test-id=$id] in: ${root.innerHTML}"))
    }

  // TODO (phase 2.6): the pause is a stopgap. Calico attaches event listeners on a background fiber, so straight after
  // mounting, a click can arrive before anything is listening and silently do nothing. The scenario harness needs a
  // real "ready for input" signal instead of a fixed wait.
  private def click(
    root: dom.Element,
    id: String
  ): IO[Unit] =
    IO.sleep(50.millis) >> IO(byTestId(root, id).getOrElse(fail(s"No [data-test-id=$id] to click")).click())

  private val failingLoader = new ChunkLoader {
    def load[A](name: String)(chunk: => js.Promise[A]): IO[A] =
      IO.raiseError(ChunkLoadFailed(name, new Exception("simulated missing chunk")))
  }

  test("the app renders") {
    JsDom.mount(App(Features(ChunkLoader.real))).use { root =>
      IO {
        assert(byTestId(root, "app").isDefined)
        assert(root.textContent.contains("Querki"), root.innerHTML)
        assert(byTestId(root, "admin-page").isEmpty)
      }
    }
  }

  test("the admin page loads lazily, from its own chunk") {
    JsDom.mount(App(Features(ChunkLoader.real))).use { root =>
      for {
        _ <- click(root, "load-admin")
        page <- waitFor(root, "admin-page")
      } yield assert(page.textContent.contains("loaded on demand"), page.innerHTML)
    }
  }

  test("a chunk that can't be loaded fails catchably") {
    JsDom.mount(App(Features(failingLoader))).use { root =>
      for {
        _ <- click(root, "load-admin")
        error <- waitFor(root, "load-failed")
      } yield {
        assert(error.textContent.contains("Couldn't load the admin part of the client"), error.innerHTML)
        assert(byTestId(root, "admin-page").isEmpty)
      }
    }
  }

  test("the real loader reports a failed import as ChunkLoadFailed") {
    // By name, so that the rejected promise is created only when the loader runs it. Created any earlier, Node would
    // see a rejection with no handler yet and abort the test run.
    def rejected =
      js.Promise.reject(new js.Error("Failed to fetch dynamically imported module")).asInstanceOf[js.Promise[Int]]
    ChunkLoader.real.load("test")(rejected).attempt.map {
      case Left(ChunkLoadFailed("test", _)) => ()
      case other                            => fail(s"Expected ChunkLoadFailed, got $other")
    }
  }
}
