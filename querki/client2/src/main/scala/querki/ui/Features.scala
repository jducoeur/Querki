package querki.ui

import scala.scalajs.js

import cats.effect.IO

/**
 * The lazily-loaded features of the client.
 *
 * Each accessor here is the *only* place core code mentions the feature: the `js.dynamicImport` body is split into its
 * own chunk by the linker, and what comes back is typed as a core trait (`Page`). Moving a feature into or out of a
 * chunk is a change to its accessor and nothing else. `bundleReport` checks that the feature packages stay out of the
 * main chunk.
 */
class Features(loader: ChunkLoader) {

  // Phase 1's proof of concept: a stub page, loaded on demand.
  def adminPage: IO[Page] =
    loader.load("admin")(js.dynamicImport[Page](querki.ui.admin.AdminPage))
}
