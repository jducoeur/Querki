package querki.golden

import upickle.default._

import models._
import querki.api._
import querki.api.ThingFunctions._
import querki.data._

/**
 * Wire-compatibility ("golden") tests for the pickled API types.
 *
 * The same source is compiled and run by two builds:
 *   - querkiShared (Scala 2.13, JVM), which is what the server and the old client use;
 *   - querkiShared3Js (Scala 3, Scala.js), which is what the new client uses.
 *
 * Each case asserts that writing the sample value produces exactly the expected JSON, and that reading that
 * JSON back produces the sample value. The expected strings were captured from the 2.13 build *before* any
 * Scala 3 changes to the picklers, so they record the actual wire format that the server speaks. If one of
 * these fails, the two sides no longer agree on the wire: fix the pickler, never the expectation (unless the
 * wire format is being changed on purpose, on both sides at once).
 *
 * See planning/newclient/13-implementation-plan.md, phase 0.5.
 */
class WireFormatTests extends munit.FunSuite {

  def golden[T : ReadWriter](
    name: String,
    value: T,
    expected: String
  )(implicit
    loc: munit.Location
  ): Unit = {
    test(name) {
      assertEquals(write(value), expected, "writing")
      assertEquals(read[T](expected), value, "reading")
    }
  }

  // ---------------------------------------------------------------------------------------------------------------
  // Sample values

  val tid = TID(".3y2848u")
  val toid = TOID(".3y2848v")

  val identity = IdentityInfo(".1", "Joe Smith", "joe")
  val user = UserInfo(".2", Seq(identity), TID(".3"), true)

  val spaceInfo = SpaceInfo(TID(".4"), Some("my-space"), "My Space", ".5", "joe", Seq.empty, Set(TID(".6")), false)

  val thingInfo = ThingInfo(
    tid,
    toid,
    Some("Some-Thing"),
    Wikitext("Some Thing"),
    TID(".7"),
    Kind.Thing,
    false,
    true,
    true,
    false,
    false,
    Some(spaceInfo),
    Set(TOID(".8")),
    Set(TOID(".9"))
  )

  val propInfo = PropInfo(TID(".a"), None, "A Prop", Seq(Kind.Thing, Kind.Space), TID(".b"), TID(".c"), false)

  // ---------------------------------------------------------------------------------------------------------------
  // Golden cases

  // Captured from the 2.13 build on 2026-12-12, before any Scala 3 changes. Pieces reused below:
  val userJson =
    """{"oid":".2","identities":[{"oid":".1","name":"Joe Smith","handle":"joe"}],"skillLevel":{"underlying":".3"},"actualUser":true}"""

  val spaceInfoJson =
    """{"$type":"SpaceInfo","oid":{"underlying":".4"},"linkName":"my-space","displayName":"My Space","ownerId":".5","ownerHandle":"joe","apps":[],"permissions":[{"underlying":".6"}],"isApp":false}"""

  val thingInfoJson =
    """{"$type":"ThingInfo","oid":{"underlying":".3y2848u"},"oid2":{"underlying":".3y2848v"},"linkName":"Some-Thing","wikiName":{"$type":"QWikitext","wiki":"Some Thing"},"modelOid":{"underlying":".7"},"kind":0,"isModel":false,"isEditable":true,"isDeleteable":true,"isInstantiatable":false,"isTag":false,"importedFrom":""" +
      spaceInfoJson + ""","flags":[{"underlying":".8"}],"perms":[{"underlying":".9"}]}"""

  val propInfoJson =
    """{"$type":"PropInfo","oid":{"underlying":".a"},"linkName":null,"displayName":"A Prop","appliesTo":[0,3],"collId":{"underlying":".b"},"typeId":{"underlying":".c"},"isShadow":false}"""

  golden("TID", tid, """{"underlying":".3y2848u"}""")
  golden("TOID", toid, """{"underlying":".3y2848v"}""")
  golden("IdentityInfo", identity, """{"oid":".1","name":"Joe Smith","handle":"joe"}""")
  golden("UserInfo", user, userJson)
  golden(
    "RequestMetadata",
    RequestMetadata("3.0.1.0", Map("a" -> "1", "b" -> "two")),
    """{"version":"3.0.1.0","pageParams":{"a":"1","b":"two"}}"""
  )
  golden(
    "ResponseWrapper (no user)",
    ResponseWrapper(None, "\"payload\""),
    """{"currentUser":null,"payload":"\"payload\""}"""
  )
  golden(
    "ResponseWrapper (with user)",
    ResponseWrapper(Some(user), "[1,2]"),
    s"""{"currentUser":$userJson,"payload":"[1,2]"}"""
  )

  golden[Wikitext](
    "Wikitext (QWikitext)",
    Wikitext("Hello *world*"),
    """{"$type":"QWikitext","wiki":"Hello *world*"}"""
  )
  golden[Wikitext](
    "Wikitext (HtmlWikitext)",
    HtmlWikitext("<b>hi</b>"),
    """{"$type":"HtmlWikitextImpl","str":"<b>hi</b>"}"""
  )
  golden[Wikitext](
    "Wikitext (Composite)",
    Wikitext("a") + HtmlWikitext("<i>b</i>"),
    """{"$type":"CompositeWikitext","contents":[{"$type":"QWikitext","wiki":"a"},{"$type":"HtmlWikitextImpl","str":"<i>b</i>"}]}"""
  )

  // Note that SpaceInfo, ThingInfo and PropInfo carry a "$type" tag even when pickled as themselves, since they
  // extend the sealed BasicThingInfo:
  golden("SpaceInfo", spaceInfo, spaceInfoJson)
  golden("ThingInfo", thingInfo, thingInfoJson)
  golden("PropInfo", propInfo, propInfoJson)
  golden[BasicThingInfo]("BasicThingInfo (ThingInfo)", thingInfo, thingInfoJson)
  golden[BasicThingInfo]("BasicThingInfo (PropInfo)", propInfo, propInfoJson)

  golden[ApiException](
    "ApiException (MiscException)",
    MiscException("oops"),
    """{"$type":"MiscException","msg":"oops"}"""
  )
  golden[ApiException](
    "ApiException (UnknownThingException)",
    UnknownThingException("Nope"),
    """{"$type":"UnknownThingException","thingId":"Nope"}"""
  )
  golden[ApiException]("ApiException (ModelLoopException)", ModelLoopException(), """{"$type":"ModelLoopException"}""")
  golden[ApiException](
    "ApiException (ValidationException)",
    ValidationException("bad"),
    """{"$type":"ValidationException","msg":"bad"}"""
  )
  golden[ApiException](
    "ApiException (NotAllowedException)",
    NotAllowedException(),
    """{"$type":"NotAllowedException"}"""
  )
  golden[ApiException](
    "ApiException (SpaceExistsException)",
    SpaceExistsException("Foo"),
    """{"$type":"SpaceExistsException","name":"Foo"}"""
  )
  golden[EditException](
    "EditException (GeneralChangeFailure)",
    GeneralChangeFailure("nope"),
    """{"$type":"GeneralChangeFailure","msg":"nope"}"""
  )

  golden[PV]("PV (BoolV)", BoolV(List(true, false)), """{"$type":"BoolV","vs":[true,false]}""")
  golden[PV]("PV (LinkV)", LinkV(List(TID(".d"))), """{"$type":"LinkV","vs":[{"underlying":".d"}]}""")
}
