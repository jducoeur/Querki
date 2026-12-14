package controllers

import javax.inject._
import play.api.mvc._

/**
 * Serves the entry page of the new (Scala 3 / Calico) client, during the rewrite. This is purely additive: the old
 * client's routes are untouched, and the new client lives alongside it (planning/newclient/14-url-scheme-and-routing.md):
 *   - `/u2/:userName/:spaceId/...` is the new client's view of a Space;
 *   - `/c2/...` is for its pages that aren't in a Space.
 *
 * The new client routes by path, not `#!` fragments, so everything after the Space (or after `/c2/`) belongs to the
 * client's own router: the server serves the same entry page for all of it. API calls still go to the existing
 * `/u/.../_apiRequest` endpoints.
 *
 * Access is open for now, while there's nothing real behind it. It gets gated per account in phase 3.7 of
 * planning/newclient/13-implementation-plan.md.
 */
class Client2Controller @Inject() (val controllerComponents: ControllerComponents) extends BaseController {

  def spaceRoot(
    userName: String,
    spaceId: String
  ) = Action {
    entryPage(routes.Client2Controller.spaceRoot(userName, spaceId).url)
  }

  def spaceNoSlash(
    userName: String,
    spaceId: String
  ) = Action {
    Redirect(routes.Client2Controller.spaceRoot(userName, spaceId))
  }

  def space(
    userName: String,
    spaceId: String,
    rest: String
  ) = Action {
    entryPage(routes.Client2Controller.spaceRoot(userName, spaceId).url)
  }

  def root(rest: String) = Action {
    entryPage(routes.Client2Controller.root("").url)
  }

  // baseHref is what relative links in rendered content resolve against, e.g. "/u2/joe/my-space/".
  private def entryPage(baseHref: String): Result =
    Ok(views.html.client2(baseHref, Client2Controller.mainScript))
}

object Client2Controller {

  /**
   * Where the new client's main module is, under /public. The linked files are served from a directory named for the
   * build (see client2Mappings in build.sbt), so a page always lazily loads chunks from its own build.
   */
  lazy val mainScript: Option[String] = {
    val name = s"client2/${querki.BuildInfo.version}/main.js"
    if (getClass.getResource(s"/public/$name") != null) Some(name) else None
  }
}
