package querki.qtext

/**
 * The Scala 3 client's Decorator hook.
 *
 * The old client's version (in scala/js) "hashifies" relative links into `#!` URLs. The new client uses
 * path-based routing instead, so relative links are left alone; see planning/newclient/14-url-scheme-and-routing.md.
 * Absorbing old-style `#!` links found in content is the router's job, not this one's.
 */
trait MainDecorator extends Decorator {}
