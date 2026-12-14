package querki.ui

import scala.scalajs.js

import cats.effect.IO

/**
 * Loads a lazily-loaded chunk of the client.
 *
 * The `js.dynamicImport` itself has to be written at the call site (it's a compiler intrinsic: its body is what gets
 * split off), so callers pass it in as `chunk`. This seam exists so that tests can make loading fail on demand. In
 * real life that happens when a deploy has removed the chunks of the build this page was loaded from.
 */
trait ChunkLoader {
  def load[A](name: String)(chunk: => js.Promise[A]): IO[A]
}

/**
 * Raised when a chunk can't be loaded. That almost always means that the client is stale: the server has been
 * redeployed since this page loaded, and the old build's chunks are gone.
 */
final case class ChunkLoadFailed(
  name: String,
  cause: Throwable
) extends Exception(s"Couldn't load the $name part of the client", cause)

object ChunkLoader {

  val real: ChunkLoader = new ChunkLoader {
    def load[A](name: String)(chunk: => js.Promise[A]): IO[A] =
      IO.fromPromise(IO(chunk)).handleErrorWith(e => IO.raiseError(ChunkLoadFailed(name, e)))
  }
}
