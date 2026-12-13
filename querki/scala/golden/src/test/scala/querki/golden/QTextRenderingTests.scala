package querki.golden

import models.Wikitext

/**
 * Golden tests for QText rendering.
 *
 * The server (querkiShared, Scala 2.13) parses QText with scala-parser-combinators 1.x, which Play pins; the new
 * client (querkiShared3Js, Scala 3) has to use 2.x, since 1.x doesn't exist for Scala 3. Both builds run these
 * same cases, so any difference in how the two versions parse shows up here. (Both builds use an empty
 * MainDecorator, so their output is directly comparable. The old client's link-hashifying MainDecorator is not
 * tested here.)
 *
 * The expected HTML was captured from the 2.13 build on 2026-12-12.
 */
class QTextRenderingTests extends munit.FunSuite {

  def rendering(
    name: String,
    qtext: String,
    expected: String
  )(implicit
    loc: munit.Location
  ): Unit = {
    test(name) {
      val actual = Wikitext(qtext).display.toString
      assertEquals(actual, expected)
    }
  }

  // Some of these record current behavior that may look surprising (the "nested" list doesn't nest, the
  // indented code block renders as a paragraph, and `&` isn't escaped). These tests pin down what the server
  // does today, so that the new client matches it; they aren't a spec.

  rendering("plain paragraph", "Hello, world.", """<div class="para">Hello, world.</div>""")
  rendering(
    "emphasis",
    "Some *em*, **strong** and `code`.",
    """<div class="para">Some <em>em</em>, <strong>strong</strong> and <code>code</code>.</div>"""
  )
  rendering("headers", "# One\n\n## Two\n\nText", "<h1>One</h1>\n<h2>Two</h2>\n<div class=\"para\">Text</div>")
  rendering(
    "unordered list",
    "* first\n* second\n* third",
    "<ul>\n<li>first</li>\n<li>second</li>\n<li>third</li>\n</ul>\n"
  )
  rendering("ordered list", "1. first\n2. second", "<ol>\n<li>first</li>\n<li>second</li>\n</ol>\n")
  rendering(
    "nested list",
    "* outer\n    * inner\n* outer again",
    "<ul>\n<li>outer\n    * inner</li>\n<li>outer again</li>\n</ul>\n"
  )
  rendering(
    "links",
    "[A Thing](A-Thing) and [external](https://example.com/x)",
    """<div class="para"><a href="A-Thing">A Thing</a> and <a href="https://example.com/x" rel="nofollow" target="_blank">external</a></div>"""
  )
  rendering(
    "class span",
    "{{myClass:styled text}}",
    """<div class="para"><span class="myClass">styled text</span></div>"""
  )
  rendering("html tags", "<div class=\"foo\">inside</div>", """<div class="para"><div class="foo">inside</div></div>""")
  rendering("blockquote", "> quoted\n> more", "<blockquote><div class=\"para\">quoted\nmore</div></blockquote>\n")
  rendering("code block", "    some code\n    more code", "<div class=\"para\">    some code\n    more code</div>")
  rendering("escapes", "a < b & c > d", """<div class="para">a &lt; b & c &gt; d</div>""")
  rendering("line breaks", "line one  \nline two", "<div class=\"para\">line one<br />\nline two</div>")
}
