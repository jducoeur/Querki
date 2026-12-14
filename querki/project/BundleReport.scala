import java.io.{ByteArrayOutputStream, File}
import java.nio.file.Files
import java.util.zip.GZIPOutputStream

import scala.annotation.tailrec

import sbt.util.Logger

/**
 * The new client's bundle report (planning/newclient/12-module-splitting.md): how big each linked chunk is, what a
 * user downloads up front, which packages are in that, and a check that no lazily-loaded feature package leaked into
 * it.
 *
 * "Up front" means main.js plus everything it imports statically, transitively. The linker puts code shared between
 * the main module and lazy chunks into separate "internal" files that main.js imports, so main.js alone isn't the
 * whole story. Chunks reached only through a dynamic `import(...)` are the lazily-loaded ones.
 *
 * Sizes come from the fullLinkJS output, which is what ships. Package membership comes from the fastLinkJS output,
 * because the minified output no longer has readable class names. Both are split identically, so their chunk files
 * have the same names.
 *
 * Scala.js encodes class names as `$c_L<fully_qualified_name>` (and traits as `$f_L...`), with `.` encoded as `_` and
 * a literal `_` as `$und`. So splitting on `_` recovers the package exactly.
 */
object BundleReport {

  private val classRef = """\$[cf]_L([A-Za-z0-9_$]+)""".r
  // Static imports only: `import ... from "./x.js"`. Dynamic ones are `import("./x.js")`, with no `from`.
  private val staticImport = """from\s*"\./([^"]+\.js)"""".r

  // How many leading package segments to group by in the report, e.g. "cats.effect" or "querki.ui":
  private val groupDepth = 2

  def run(
    fullDir: File,
    fastDir: File,
    featurePackages: Seq[String],
    log: Logger
  ): Unit = {
    val chunks = jsFiles(fullDir)
    if (chunks.isEmpty)
      sys.error(s"bundleReport: no .js files in $fullDir")
    if (!new File(fastDir, "main.js").exists)
      sys.error(s"bundleReport: no main.js in $fastDir")

    val upFront = staticClosure(fastDir, Set("main.js"), List("main.js"))
    val sizes = chunks.map { f =>
      val bytes = Files.readAllBytes(f.toPath)
      f.getName -> ((bytes.length, gzipSize(bytes)))
    }.toMap

    log.info(s"Bundle report for ${fullDir.getName} (sizes from fullLinkJS, minified):")
    chunks.map(_.getName).sortBy(name => (!upFront(name), name)).foreach { name =>
      val (raw, gz) = sizes(name)
      val kind = if (upFront(name)) "up front" else "lazy"
      log.info(f"  $kind%-9s $name%-55s ${kb(raw)}%10s  (gzipped ${kb(gz)})")
    }
    val (upRaw, upGz) = upFront.toSeq.map(sizes).foldLeft((0, 0)) { case ((r, g), (r2, g2)) => (r + r2, g + g2) }
    log.info(s"  Total up front: ${kb(upRaw)} (gzipped ${kb(upGz)})")

    val upFrontClasses = upFront.flatMap(name => classesIn(new File(fastDir, name)))
    val byGroup = upFrontClasses.groupBy(cls => packageOf(cls).split('.').take(groupDepth).mkString("."))
    log.info(s"Loaded up front: ${upFrontClasses.size} classes, by package (top $groupDepth levels):")
    byGroup.toSeq.sortBy { case (pkg, classes) => (-classes.size, pkg) }.foreach { case (pkg, classes) =>
      log.info(f"  ${classes.size}%5d  $pkg")
    }

    val leaked = for {
      feature <- featurePackages
      cls <- upFrontClasses.toSeq
      if packageOf(cls) == feature || packageOf(cls).startsWith(feature + ".")
    } yield cls
    if (leaked.nonEmpty) {
      leaked.sorted.foreach(cls => log.error(s"  loaded up front: $cls"))
      sys.error(
        "bundleReport: feature packages leaked into what's loaded up front. Core code must reach features only " +
          "through their lazy accessors (js.dynamicImport); see planning/newclient/12-module-splitting.md."
      )
    }
    log.info(s"No feature package (${featurePackages.mkString(", ")}) is loaded up front.")
  }

  // The files reachable from `todo` through static imports.
  @tailrec
  private def staticClosure(
    dir: File,
    seen: Set[String],
    todo: List[String]
  ): Set[String] = todo match {
    case Nil => seen
    case name :: rest =>
      val imported = staticImport.findAllMatchIn(read(new File(dir, name))).map(_.group(1)).toList
      val fresh = imported.filterNot(seen)
      staticClosure(dir, seen ++ fresh, fresh ++ rest)
  }

  private def jsFiles(dir: File): Seq[File] =
    Option(dir.listFiles).toSeq.flatten.filter(_.getName.endsWith(".js")).sortBy(_.getName)

  private def read(f: File): String = new String(Files.readAllBytes(f.toPath), "UTF-8")

  private def classesIn(f: File): Set[String] =
    classRef.findAllMatchIn(read(f)).map(m => decode(m.group(1))).toSet

  // querki_ui_admin_AdminPage$ -> querki.ui.admin.AdminPage$
  private def decode(encoded: String): String =
    encoded.split('_').map(_.replace("$und", "_")).mkString(".")

  private def packageOf(cls: String): String = {
    val i = cls.lastIndexOf('.')
    if (i < 0) "" else cls.substring(0, i)
  }

  private def gzipSize(bytes: Array[Byte]): Int = {
    val out = new ByteArrayOutputStream()
    val gz = new GZIPOutputStream(out)
    gz.write(bytes)
    gz.close()
    out.size
  }

  private def kb(n: Int): String = f"${n / 1024.0}%.1f KB"
}
