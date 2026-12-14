package querki.ui

import calico.html.io.*

/**
 * Stable hooks for tests to find elements by, independent of layout and styling (planning/newclient/10-testing-
 * strategy.md, decision 4). Rendered as `data-test-id="..."`.
 */
object TestHooks {
  def testId(name: String) = dataAttr("test-id") := name
}
