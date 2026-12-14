import sbt.Project.projectToRef

import com.typesafe.sbt.packager.docker._
// shadow sbt-scalajs' crossProject and CrossType from Scala.js 0.6.x
import sbtcrossproject.CrossPlugin.autoImport.{crossProject, CrossType}

// The Scala.js clients the server serves. querkiClient2 is the new (Scala 3 / Calico) client, served alongside the old
// one at /u2/ during the rewrite; see planning/newclient/13-implementation-plan.md:
lazy val clients = Seq(querkiClient, querkiClient2)

lazy val scalaV = "2.13.18"
lazy val akkaV = "2.6.21"
lazy val appV = "3.0.2.0-SNAPSHOT"

lazy val sharedSrcDir = "scala"
// Test sources compiled by both the 2.13 and the Scala 3 builds of the shared code:
lazy val goldenTestDir = "scala/golden/src/test/scala"
lazy val munitV = "1.1.1"

lazy val excludedFromCoverage = Seq(
  // TEMP: exclude some client-side stuff from coverage, since we're not even running the tests over there currently:
  // TODO: once we've ported the client and rebuilt the tests over there, remove most of these exclusions:
  "org.querki.*",
  "querki.display.*",
  "querki.pages.*",
  "querki.print.*",
  "views.html"
)

coverageFailOnMinimum := true
// TODO: these numbers are terrible. Gradually drag them up towards 100:
coverageMinimumStmtTotal := 37
coverageMinimumBranchTotal := 40

val querkiScalacOptions = Seq(
  "-deprecation",
  "-feature",
  // Higher-kinded types stop giving a warning around Scala 2.13.1; remove this flag then:
  "-language:higherKinds",
  "-language:implicitConversions",
  // Works around spurious unused-import warnings from Twirl; this completely silences warnings in Twirl.
  // Suggested here https://github.com/playframework/twirl/issues/105#issuecomment-782985171
  // and then narrowed to do exactly what we want.
  // See https://www.scala-lang.org/2021/01/12/configuring-and-suppressing-warnings.html for details.
  "-Wconf:cat=unused-imports&src=twirl/.*:is",
  // Suppress auto-application deprecation from autowire's route macro (can't fix in macro-generated code):
  "-Wconf:msg=Auto-application to:s",
  // Suppress top-level wildcard warning in fastparse parser definitions (idiomatic fastparse pattern):
  "-Wconf:msg=Top-level wildcard is not allowed:s",
  // Suppress unchecked erasure warnings (type pattern erasure is unavoidable in these cases):
  "-Wconf:msg=is unchecked since it is eliminated by erasure:s",
  // Suppress unicode arrow deprecation (from copied Akka code in ReceivePipeline):
  "-Wconf:msg=unicode arrow:s",
  // Suppress deprecated HashMap inheritance warning (legacy code):
  "-Wconf:msg=HashMap will be made final:s",
  // Suppress replaceAllLiterally deprecation (trivial, fix later):
  "-Wconf:msg=replaceAllLiterally:s",
  // Suppress non-exhaustive match warnings (existing code pattern):
  "-Wconf:msg=match may not be exhaustive:s",
  // Suppress symbol literal deprecation (in Twirl templates):
  "-Wconf:msg=symbol literal is deprecated:s",
  // Suppress various 2.13 collection deprecations (to be fixed incrementally):
  "-Wconf:msg=Use .view.mapValues:s",
  "-Wconf:msg=Use .view.filterKeys:s",
  "-Wconf:msg=deprecated.*for collections of type Iterable:s",
  "-Wconf:msg=Use LazyList instead of Stream:s",
  "-Wconf:msg=Use a scala.collection.mutable.MultiDict:s",
  "-Wconf:msg=Passing an explicit array value to a Scala varargs:s",
  "-Wconf:msg=any2stringadd in object Predef is deprecated:s",
  "-Wconf:msg=Adding a number and a String is deprecated:s",
  "-Wconf:msg=Implicit injection of \\+ is deprecated:s",
  "-Wconf:msg=newBuilder in object StringBuilder is deprecated:s",
  // Suppress Array to IndexedSeq conversion deprecation (generated code):
  "-Wconf:msg=copyArrayToImmutableIndexedSeq:s",
  // Suppress method override parameter list mismatch (generated or macro code):
  "-Wconf:msg=method with a single empty parameter list overrides:s",
  // Turns on verbose warnings, if we need the category name for a given warning:
  //"-Wconf:any:wv",
  "-Xfatal-warnings",
  "-Ywarn-unused:imports",
)

ThisBuild / Test / parallelExecution := false

// HACK: this is awful, but the AWS library is trying to install databind 2.12.3, and the Scala code intentionally
// crashes when that's the case. So let's pull the versions back to the Play one:
ThisBuild / dependencyOverrides ++= Seq(
  "com.fasterxml.jackson.core" % "jackson-databind" % "2.11.4",
  "com.fasterxml.jackson.core" % "jackson-core" % "2.11.4",
  "org.scala-lang.modules" %% "scala-xml" % "2.3.0"
)

lazy val querkiServer = (project in file("scalajvm")).settings(
  scalaVersion := scalaV,
  version := appV,
  scalaJSProjects := clients,
  pipelineStages := Seq(digest, gzip),
  Assets / pipelineStages := Seq(scalaJSPipeline),
  // Needed for the in-memory Cassandra driver, used during tests:
//  resolvers += "dnvriend".at("http://dl.bintray.com/dnvriend/maven"),
  // To prevent duplicate-artifact errors in Stage:
  Compile / packageSrc / publishArtifact := false,
  coverageExcludedPackages := excludedFromCoverage.mkString(";"),
  dependencyOverrides += "com.datastax.oss" % "java-driver-core-shaded" % "4.6.1",
  libraryDependencies ++= sharedDependencies.value ++ Seq(
    // Main Play dependencies
    jdbc,
    // anorm,
    filters,
    guice,
    "org.playframework.anorm" %% "anorm" % "2.7.0",
    "mysql" % "mysql-connector-java" % "8.0.33",
    // TODO: this has apparently become jakarta.mail-api and moved on to a new major version. Also needs upgrading:
    "com.sun.mail" % "javax.mail" % "1.6.2",
    // TODO: currently up to 2.0.1 -- do the major bump eventually:
    "com.sun.mail" % "smtp" % "1.5.0",
    "com.sun.mail" % "mailapi" % "1.6.2",
    "com.github.nscala-time" %% "nscala-time" % "3.0.0",
    "com.typesafe.akka" %% "akka-testkit" % akkaV,
    // TODO: does't exist for Akka 2.6 -- do we care? Probably not.
//    "com.typesafe.akka" %% "akka-contrib" % akkaV,
    "com.typesafe.akka" %% "akka-cluster-tools" % akkaV,
    "com.typesafe.akka" %% "akka-cluster-sharding" % akkaV,
    "com.typesafe.akka" %% "akka-cluster" % akkaV,
    "com.typesafe.akka" %% "akka-slf4j" % akkaV,
    "com.typesafe.akka" %% "akka-persistence" % akkaV,
    // We've been getting weird errors trying to connect to Cassandra; there seems to be evidence that the right
    // fix it to use the shaded version of the driver, which includes a shaded version of Netty. Try to keep
    // the version of java-driver-core-shaded lined up with the transitive dependency (akka-persistence-cassandra ->
    // akka-stream-alpakka-cassandra -> java-driver-core).
    ("com.typesafe.akka" %% "akka-persistence-cassandra" % "1.0.1")
      .exclude("com.datastax.oss", "java-driver-core"),
    "com.datastax.oss" % "java-driver-core-shaded" % "4.6.1",
    "com.typesafe.akka" %% "akka-persistence-query" % akkaV,
    "com.typesafe.akka" %% "akka-distributed-data" % akkaV,
    "com.typesafe.akka" %% "akka-cluster-typed" % akkaV,
    "org.imgscalr" % "imgscalr-lib" % "4.2",
    // TODO: need to migrate this to 2.x before EOY 2025!
    "com.amazonaws" % "aws-java-sdk" % "1.12.99",
    // TODO: pull back out into a library after upgrades:
//    "org.querki" %% "requester" % "2.6",
    "io.altoo" %% "akka-kryo-serialization" % "1.1.0",
    // TODO: upgrade after we're on sbt 1.x:
    "com.lihaoyi" %% "pprint" % "0.9.0",
    "com.lihaoyi" %% "sourcecode" % "0.4.2",
    // Only used for debugging at this point; uncomment when needed:
    // "com.github.pathikrit" %% "better-files" % "3.9.2",
    "org.typelevel" %% "cats-core" % "2.13.0",
    "org.typelevel" %% "cats-effect" % "2.5.5",
    "co.fs2" %% "fs2-core" % "2.5.12",
    "com.github.julien-truffaut" %% "monocle-core" % "2.1.0",
    "com.github.julien-truffaut" %% "monocle-macro" % "2.1.0",
    "org.scala-lang.modules" %% "scala-xml" % "2.4.0",
    // A simple Base64 library, for embedding stuff into HTML:
    // TODO: can/should we replace this with upickle? I don't think base64 is gaining us anything interesting:
    "com.github.marklister" %% "base64" % "0.3.0",
    // We are also using BooPickle for embedding:
    // TODO: at this point, we probably should replace this with upickle, using one of the compact encodings:
    "io.suzaku" %% "boopickle" % "1.5.0",
    // We use JSoup for HTML cleaning:
    "org.jsoup" % "jsoup" % "1.11.2",
    // For graphql processing:
    "org.sangria-graphql" %% "sangria" % "3.5.3",
    "com.chuusai" %% "shapeless" % "2.3.13",
    //
    // TEST-ONLY DEPENDENCIES:
    // ScalaTest can't upgrade until scalatestplus-play does, and *that* can't upgrade until we hit Play 3.0. So
    // this is a bit stuck for now:
    "org.scalatest" %% "scalatest" % "3.1.4" % "test",
    "org.scalatestplus.play" %% "scalatestplus-play" % "5.1.0" % "test",
    // Powerful structural-diffing library: https://github.com/xdotai/diff
    // This will need replacing with a different library after Scala 2.12!
//    "ai.x" %% "diff" % "2.0.1" % "test",
    // In-memory H2 database, for simulating MySQL:
    "com.h2database" % "h2" % "1.4.192" % "test",
    // In-memory Akka Persistence driver, used for tests. Probably need to switch to a fork for Akka 2.6!
    // Eg, https://github.com/firstbirdtech/akka-persistence-inmemory and thence
    // https://github.com/alstanchev/pekko-persistence-inmemory
    "com.firstbird" %% "akka-persistence-inmemory" % "2.6.0" % "test"
  ),
  // Docker configuration
  // Temurin JRE 11 on Debian slim — includes bash out of the box, JRE-only so much smaller than a full JDK.
  dockerBaseImage := "eclipse-temurin:11-jre-jammy",
  dockerExposedPorts := Seq(9000),
  // When running server tests, use this alternate config file, which uses the in-memory persistence
  // instead of on-disk:
  Test / javaOptions += "-Dconfig.file=conf/application.test.conf",
  Test / fork := true,
  // So that the FullMidTests can run:
  Test / envVars := Map("QUERKI_ENV" -> "scenario"),
  // Don't let testOnly (and thus the utst / ftst aliases) fan out to the aggregated Scala.js client, whose
  // test runner currently crashes; see the TODO on .aggregate below:
  Test / testOnly / aggregate := false,
  // For cats:
  scalacOptions ++= querkiScalacOptions,
  buildInfoKeys := Seq[BuildInfoKey](name, version, scalaVersion, sbtVersion),
  buildInfoPackage := "querki"
)
// NOTE: we need to turn on akka-http and turn off Netty, because the version of Netty built into
// Play 2.5 conflicts with the version in the AWS SDK:
  .enablePlugins(JavaAppPackaging, PlayScala, BuildInfoPlugin, PlayAkkaHttpServer, DockerPlugin, SbtWeb)
  .disablePlugins(PlayNettyServer)

  // TODO: this aggregate is how we pull in the client and get it to compile, but it's too broad:
  // it causes the system to run the Client during unit testing, which we don't want. We need to
  // figure out how to restructure such that the client gets *built* but not *tested*, at least
  // for now.
  .aggregate(querkiClient).dependsOn(querkiSharedJvm)

def toPathMapping(f: File): (File, String) = f -> f.getName

lazy val querkiClient = (project in file("scalajs")).settings(
  scalaVersion := scalaV,
  version := appV,
  scalacOptions ++= querkiScalacOptions,
  scalaJSUseMainModuleInitializer := true,
//  sourceMapsDirectories += file(sharedSrcDir),

  // Javascript libraries we require:
  packageJSDependencies / skip := false,
  // Turn off client-side unit testing for now:
  test := {},
  jsDependencies += ("org.webjars" % "jquery" % "2.2.1" / "jquery.js").minified("jquery.min.js"),
  jsDependencies += (ProvidedJS / "jquery-ui-1.10.0.custom.js").minified("jquery-ui-1.10.0.custom.min.js").dependsOn(
    "jquery.js"
  ),
  jsDependencies += (ProvidedJS / "jquery.manifest.js").minified("jquery.manifest.min.js").dependsOn("jquery.js"),
  jsDependencies += (ProvidedJS / "jquery.ui.touch-punch.js").minified("jquery.ui.touch-punch.min.js").dependsOn(
    "jquery-ui-1.10.0.custom.js"
  ),
  jsDependencies += ("org.webjars" % "bootstrap" % "3.3.6" / "bootstrap.js").minified("bootstrap.min.js").dependsOn(
    "jquery.js"
  ),
  jsDependencies += (ProvidedJS / "jquery.autosize.min.js").dependsOn("jquery.js"),
  jsDependencies += (ProvidedJS / "jquery.raty.js").minified("jquery.raty.min.js").dependsOn("jquery.js"),
  jsDependencies += (ProvidedJS / "jquery.histogram.js").dependsOn("jquery.js"),
  jsDependencies += ("org.webjars" % "bootstrap-datepicker" % "1.6.1" / "bootstrap-datepicker.js").minified(
    "bootstrap-datepicker.min.js"
  ).dependsOn("bootstrap.js"),
  jsDependencies += (ProvidedJS / "load-image.min.js").dependsOn("jquery-ui-1.10.0.custom.js"),
  jsDependencies += (ProvidedJS / "canvas-to-blob.min.js").dependsOn("load-image.min.js"),
  jsDependencies += (ProvidedJS / "jquery.iframe-transport.js").minified("jquery.iframe-transport.min.js").dependsOn(
    "load-image.min.js"
  ),
  jsDependencies += (ProvidedJS / "jquery.fileupload.js").minified("jquery.fileupload.min.js").dependsOn(
    "jquery.iframe-transport.js"
  ),
  jsDependencies += (ProvidedJS / "jquery.fileupload-process.js").minified(
    "jquery.fileupload-process.min.js"
  ).dependsOn("jquery.fileupload.js"),
  jsDependencies += (ProvidedJS / "jquery.fileupload-image.js").minified("jquery.fileupload-image.min.js").dependsOn(
    "jquery.fileupload.js"
  ),
  // Formerly in the jsTree Facade library. We *might* remove this line when that gets pulled back out to be a library,
  // but it may make more sense to change the library to not include this itself (so as to avoid eviction problems):
  jsDependencies += ("org.webjars" % "jstree" % "3.2.1" / "jstree.js").minified("jstree.min.js"),
  // This currently has dependency issues, so we're instead making it ProvidedJS for now. At some point, see if we
  // can iron those out and do this properly:
  // jsDependencies += ("org.webjars.npm" % "moment" % "2.22.2" / "moment.js").minified("moment.min.js"),
  // jsDependencies += ("org.webjars.npm" % "moment-timezone" % "0.5.25" / "moment-timezone.js"),
  jsDependencies += (ProvidedJS / "moment.js").minified("moment.min.js"),
  jsDependencies += (ProvidedJS / "moment-timezone.js").dependsOn("moment.js"),
  Compile / fastLinkJS / jsMappings += toPathMapping((Compile / packageJSDependencies).value),
  Compile / fullLinkJS / jsMappings += toPathMapping((Compile / packageMinifiedJSDependencies).value),
  buildInfoKeys := Seq[BuildInfoKey](name, version, scalaVersion, sbtVersion),
  buildInfoPackage := "querki",
  // Without this, sbt-web-scalajs only outputs the fastOpt files, but when we dockerize we expect the fullOpt ones:
  scalaJSStage := FullOptStage,
  libraryDependencies ++= sharedDependencies.value ++ Seq(
    // Necessary in order to get performant and reliable Futures in SJS. See
    //   https://github.com/scala-js/scala-js-macrotask-executor
    "org.scala-js" %%% "scala-js-macrotask-executor" % "1.1.1",
    "com.lihaoyi" %%% "scalarx" % "0.4.3",
    // Note that upgrading this requires matching versions of moment.js and moment-timezone above. See matrix at
    //   https://github.com/vpavkin/scala-js-momentjs
    "ru.pavkin" %%% "scala-js-momentjs" % "0.10.3",
    "org.querki" %%% "querki-jsext" % "0.12",
    "org.querki" %%% "jquery-facade" % "2.1",
    // TODO: after evolving everything, pull these back out to their libraries:
    // "org.querki" %%% "bootstrap-datepicker-facade" % "0.9",
    // "org.querki" %%% "jstree-facade" % "0.5",
    // "org.querki" %%% "squery" % "0.1"
    // "org.querki" %%% "gadgets" % "0.3"
  )
).enablePlugins(ScalaJSPlugin, ScalaJSWeb, JSDependenciesPlugin, BuildInfoPlugin).dependsOn(querkiSharedJs)

// See https://github.com/portable-scala/sbt-crossproject/tree/v0.5.0?tab=readme-ov-file#migration-from-scalajs-default-crossproject
lazy val querkiShared =
  crossProject(JSPlatform, JVMPlatform)
    .withoutSuffixFor(JVMPlatform)
    .crossType(CrossType.Full)
    .in(file("scala"))
    .settings(
      scalaVersion := scalaV,
      version := appV,
      // These sources are also compiled by Scala 3 (querkiShared3Js), so have 2.13 flag Scala 3 incompatibilities:
      scalacOptions += "-Xsource:3"
    ).
// Needed for Twirl's Html class. Note that we must *not* use PlayScala here -- it mucks up CrossProject:
    jvmConfigure(_.enablePlugins(SbtTwirl)).jvmSettings(
      scalacOptions ++= querkiScalacOptions,
      libraryDependencies ++= sharedDependencies.value ++ Seq(
        // Pinned at 1.x: Play 2.8, anorm and ssl-config all depend on 1.1.2, and 2.x isn't binary-compatible.
        // The shared sources also compile against 2.x, which the Scala 3 build (querkiShared3Js) uses.
        // TODO: bump when we upgrade Play.
        "org.scala-lang.modules" %% "scala-parser-combinators" % "1.1.2",
        "org.scalameta" %% "munit" % munitV % Test
      ),
      // The wire-format golden tests, shared with querkiShared3Js:
      Test / unmanagedSourceDirectories += (ThisBuild / baseDirectory).value / goldenTestDir
    ).jsConfigure(_.enablePlugins(ScalaJSWeb, JSDependenciesPlugin)).jsSettings(
//    sourceMapsBase := baseDirectory.value / "..",
      scalacOptions ++= querkiScalacOptions,
      libraryDependencies ++= sharedDependencies.value ++ Seq(
        // Kept in step with the JVM side, so that the old client parses QText exactly as the server does:
        "org.scala-lang.modules" %%% "scala-parser-combinators" % "1.1.2"
      ),
      test := {}
    )
lazy val querkiSharedJvm = querkiShared.jvm
lazy val querkiSharedJs = querkiShared.js

// The shared code again, compiled with Scala 3 for Scala.js, for the new Calico client (see
// planning/newclient/13-implementation-plan.md, phase 0). It reads the same source directories as querkiShared,
// but is a separate project so that it carries only what the new client needs:
//   - no autowire (Scala 2 only; the new client has its own RPC layer);
//   - scala-parser-combinators 2.x (1.x doesn't exist for Scala 3);
//   - its own MainDecorator in scala/js3, instead of the old client's link-hashifying one in scala/js.
lazy val scala3V = "3.3.7"

lazy val scala3Options = Seq(
  "-deprecation",
  "-feature",
  "-language:implicitConversions",
  "-Werror",
  "-Wunused:imports"
)
// sbt-web-scalajs (ScalaJSWeb) adds its -scalajs-mapSourceURI option to both Compile and Test, and Test inherits
// Compile's, so the test compile sees it twice. Scala 2 doesn't mind; Scala 3 calls it an error:
lazy val dedupTestScalacOptions = Test / scalacOptions := (Test / scalacOptions).value.distinct
// TODO: coverage for the new client. Scala 3's built-in coverage (which sbt-scoverage uses for Scala 3) doesn't work
// on Scala.js: the instrumented code links against JVM-only internals of TrieMap and fails to link, and the
// instrumentation also crashes the compiler on js.dynamicImport. Off for the Scala 3 JS projects, so that a global
// `sbt coverage ...` doesn't break them. See planning/newclient/13-implementation-plan.md, step 1.5.
lazy val scala3JsNoCoverage = coverageEnabled := false

lazy val querkiShared3Js = (project in file("scala/js3"))
  .enablePlugins(ScalaJSPlugin, ScalaJSWeb)
  .settings(
    scalaVersion := scala3V,
    version := appV,
    scalacOptions ++= scala3Options,
    dedupTestScalacOptions,
    scala3JsNoCoverage,
    Compile / unmanagedSourceDirectories := Seq(
      (ThisBuild / baseDirectory).value / sharedSrcDir / "shared" / "src" / "main" / "scala",
      (ThisBuild / baseDirectory).value / sharedSrcDir / "js" / "src" / "main" / "scala",
      baseDirectory.value / "src" / "main" / "scala"
    ),
    // Replaced by scala/js3's version, above:
    Compile / unmanagedSources / excludeFilter := HiddenFileFilter || new SimpleFileFilter(f =>
      f.getPath.endsWith("js/src/main/scala/querki/qtext/MainDecorator.scala") &&
        !f.getPath.contains("js3")
    ),
    libraryDependencies ++= Seq(
      "com.lihaoyi" %%% "upickle" % "4.2.1",
      "com.lihaoyi" %%% "scalatags" % "0.13.1",
      "com.lihaoyi" %%% "fastparse" % "3.1.1",
      "org.scala-lang.modules" %%% "scala-parser-combinators" % "2.4.0",
      "org.scalameta" %%% "munit" % munitV % Test
    ),
    // The wire-format golden tests, shared with querkiShared (the 2.13 JVM build):
    Test / unmanagedSourceDirectories := Seq((ThisBuild / baseDirectory).value / goldenTestDir)
  )

// The new client: Scala 3 + Calico. See planning/newclient/, especially 13-implementation-plan.md and
// 12-module-splitting.md. The main points:
//   - ES-module output, so that the linker can split rarely-used features into lazily-loaded chunks
//     (js.dynamicImport);
//   - the linker output goes into a directory whose name includes appV, so that a page loaded from one build never
//     lazily loads a chunk from another (chunks from different builds are incompatible);
//   - not aggregated into querkiServer: it's linked when the server's assets are built (scalaJSProjects), and tested
//     via utst;
//   - tests run on plain Node with jsdom installed by the tests themselves (JSDOMNodeJSEnv can't run ES modules), so
//     `mise run client-npm` must have been run once.
lazy val calicoV = "0.2.3"

lazy val querkiClient2 = (project in file("client2"))
  .enablePlugins(ScalaJSPlugin, ScalaJSWeb)
  .dependsOn(querkiShared3Js)
  .settings(
    scalaVersion := scala3V,
    version := appV,
    scalacOptions ++= scala3Options,
    dedupTestScalacOptions,
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
    // As for the old client: without this, sbt-web-scalajs only outputs the fastOpt files:
    scalaJSStage := FullOptStage,
    // ... but tests don't need the slow full link:
    Test / scalaJSStage := FastOptStage,
    // Serve the linked files from a directory named for the build, /assets/client2/<appV>/, so that a page only ever
    // lazily loads chunks from its own build. sbt-web-scalajs serves them as <linker output dir name>/<file>; rewrite
    // that here, rather than renaming the linker's output directory itself (the linker's up-to-date check doesn't
    // notice a renamed output directory, so a version bump would point at a directory that was never written).
    Compile / fullLinkJS / jsMappings := client2Mappings((Compile / fullLinkJS / jsMappings).value),
    Compile / fastLinkJS / jsMappings := client2Mappings((Compile / fastLinkJS / jsMappings).value),
    scala3JsNoCoverage,
    // The new client has its own scalafmt config (scalafmt 3, Scala 3 dialect); see client2/.scalafmt.conf:
    scalafmtConfig := baseDirectory.value / ".scalafmt.conf",
    libraryDependencies ++= Seq(
      "com.armanbilge" %%% "calico" % calicoV,
      "org.typelevel" %%% "munit-cats-effect" % "2.1.0" % Test
    ),
    bundleReport := BundleReport.run(
      (Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value,
      (Compile / fastLinkJS / scalaJSLinkerOutputDirectory).value,
      featurePackages = Seq("querki.ui.admin"),
      log = streams.value.log
    ),
    bundleReport := bundleReport.dependsOn(Compile / fullLinkJS, Compile / fastLinkJS).value
  )

// The new client's served path: client2/<appV>/<file>. Must match controllers.Client2Controller.mainScript.
def client2Mappings(mappings: Seq[(File, String)]): Seq[(File, String)] =
  mappings.map { case (file, _) => file -> s"client2/$appV/${file.getName}" }

lazy val bundleReport = taskKey[Unit]("Report the new client's chunk sizes, and check that no feature package is in the main chunk")

lazy val sharedDependencies = Def.setting(Seq(
  "com.lihaoyi" %%% "upickle" % "4.2.1",
  "com.lihaoyi" %%% "autowire" % "0.3.3",
  "com.lihaoyi" %%% "scalatags" % "0.13.1",
  "com.lihaoyi" %%% "fastparse" % "3.1.1"
  // TODO: pull this back out into a library again after we're done with upgrades:
//  "org.querki" %%% "shocon" % "0.4",
))

// utst -- run the Unit Tests. This includes the wire-format/QText golden tests on both the 2.13 (JVM) and Scala 3
// (Scala.js, on Node) builds of the shared code; see scala/golden.
addCommandAlias(
  "utst",
  ";querkiShared/test ;querkiShared3Js/test ;querkiClient2/test ;querkiServer/testOnly -- -l org.scalatest.tags.Slow"
)
// fmt / fmtCheck -- format (or check) everything. A plain scalafmtAll from querkiServer reaches the old client (via
// .aggregate) but not the shared projects, so list them all:
addCommandAlias(
  "fmt",
  ";querkiServer/scalafmtAll ;querkiShared/scalafmtAll ;querkiSharedJS/scalafmtAll ;querkiShared3Js/scalafmtAll ;querkiClient2/scalafmtAll ;scalafmtSbt"
)
addCommandAlias(
  "fmtCheck",
  ";querkiServer/scalafmtCheckAll ;querkiShared/scalafmtCheckAll ;querkiSharedJS/scalafmtCheckAll ;querkiShared3Js/scalafmtCheckAll ;querkiClient2/scalafmtCheckAll"
)
// ftst -- run the Functional (browser) Tests:
addCommandAlias("ftst", "querkiServer/testOnly -- -n org.scalatest.tags.Slow")

Global / onLoad := (Global / onLoad).value.andThen("project querkiServer" :: _)

// Do we care about this? We essentially never use "run" any more; we run inside Docker instead:
run / fork := true
