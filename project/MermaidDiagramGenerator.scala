import sbt._
import sbt.Keys._
import scala.sys.process.ProcessLogger

/** Launches the mermaid submodule's MermaidMain as a subprocess to generate
  * Mermaid class diagrams from compiled TASTy files.
  *
  * The subprocess runs on Scala 3 and uses tasty-query, which cannot run
  * inside sbt's own Scala 2.12 JVM. sbt's role here is purely to:
  *   1. Assemble the arguments (output dir, module classpath entries, full cp)
  *   2. Fork the process using the mermaid submodule's classpath
  *   3. Report success or failure
  *
  * Settings (configure in build.sbt on the root project):
  *   mermaidOutputDir      -- where .mmd files are written (default: docs/diagrams/)
  *   mermaidGroups         -- explicit groups: name -> root FQNs (empty = per-module)
  *   mermaidIncludeObjects -- include Scala objects (default: false)
  *   mermaidMembersMax     -- max members shown per type box IF any concrete members are shown "...(N more)" (default: 10)
  */
object MermaidDiagramGenerator extends AutoPlugin {

  override def trigger = noTrigger

  object autoImport {
    val generateMermaidDiagram =
      taskKey[Unit]("Generate Mermaid class diagrams from compiled TASTy (via subprocess)")

    val mermaidDiagramCheck =
      taskKey[Unit]("Fail if the checked-in type diagrams are not what the build would generate")

    val mermaidOutputDir =
      settingKey[File]("Output directory for .mmd files (default: docs/diagrams/)")

    /** Explicit diagram groups. Key = output filename stem, value = root FQNs or
      * simple names. If empty, one diagram per sbt module is produced automatically.
      */
    val mermaidGroups =
      settingKey[Map[String, Seq[String]]]("Explicit diagram groups: name -> root FQNs (empty = per-module)")

    val mermaidIncludeObjects =
      settingKey[Boolean]("Include Scala objects in diagrams (default: false)")

    val mermaidMembersMax =
      settingKey[Int]("Max members shown per type box (only applies IF any concrete members are shown) '...' (default: 10)")
  }

  import autoImport.*

  /** Generates the diagrams into `outDir` and returns the files written, sorted by name.
    *
    * NOTE every failure below is a `sys.error` rather than a `log.error`. It used to be the
    * latter, so a subprocess that exited non-zero left the task GREEN -- and `MermaidMain` exits 1
    * deliberately when it extracts no types, a guard written for issue #645 precisely because a
    * total tasty-query failure had written six empty diagrams over the real ones. The guard was
    * reporting correctly and sbt was discarding the answer, which is #645's own shape one layer
    * up, and #217's before it. A generator that cannot fail cannot be the basis of a check.
    */
  private def run(
                   log:      sbt.util.Logger,
                   outDir:   File,
                   groups:   Map[String, Seq[String]],
                   inclObj:  Boolean,
                   maxMem:   Int,
                   struct:   sbt.internal.BuildStructure,
                   refs:     Seq[sbt.ProjectRef],
                   sv:       String,
                   fullCp:   Seq[File],
                   st:       sbt.State
                 ): Seq[File] = {

    // -------------------------------------------------------------------------
    // 1. Locate compiled classes dirs for every aggregated module
    // -------------------------------------------------------------------------
    val moduleClassDirs: Seq[(String, File)] = refs.flatMap { ref =>
      Project.getProjectForReference(ref, struct).flatMap { proj =>
        if (proj.id == "mermaid") None
        else {
          val dir = proj.base / "target" / s"scala-$sv" / "classes"
          if (dir.exists()) Some(proj.id -> dir)
          else {
            log.warn(s"[MermaidDiagramGenerator] ${proj.id}: no classes at $dir -- run compile first")
            None
          }
        }
      }
    }

    if (moduleClassDirs.isEmpty)
      sys.error("[MermaidDiagramGenerator] No compiled modules found. Run 'compile' first.")

    log.info(s"[MermaidDiagramGenerator] Modules: ${moduleClassDirs.map(_._1).mkString(", ")}")

    // -------------------------------------------------------------------------
    // 2. Build the argument list for MermaidMain
    // -------------------------------------------------------------------------
    val explicitMode = groups.nonEmpty

    val moduleArgs: Seq[String] =
      if (explicitMode)
        groups.toSeq.map { case (name, roots) => s"$name:${roots.mkString(",")}" }
      else
        moduleClassDirs.map { case (name, dir) => s"$name:${dir.getAbsolutePath}" }

    // Include module classes dirs in the cp so tasty-query resolves cross-module refs
    val allCpFiles: Seq[File] = (fullCp ++ moduleClassDirs.map(_._2)).distinct

    val mainArgs: Seq[String] =
      Seq(outDir.getAbsolutePath, maxMem.toString, inclObj.toString, explicitMode.toString) ++
        moduleArgs ++
        Seq("--cp") ++
        allCpFiles.map(_.getAbsolutePath)

    // -------------------------------------------------------------------------
    // 3. Locate the mermaid submodule's runtime classpath
    // -------------------------------------------------------------------------
    val mermaidCp: Seq[File] =
      Project.runTask(LocalProject("mermaid") / Compile / fullClasspath, st) match {
        case Some((_, Value(cp))) => cp.files
        case Some((_, Inc(inc))) =>
          sys.error(s"[MermaidDiagramGenerator] Failed to get mermaid classpath: $inc")
        case None =>
          sys.error("[MermaidDiagramGenerator] mermaid project not found -- is it defined in build.sbt?")
      }

    // -------------------------------------------------------------------------
    // 4. Fork the subprocess
    // -------------------------------------------------------------------------
    val mainClass = "com.phasmidsoftware.mermaid.MermaidMain"

    // Explicitly locate mermaid's classes dir — fullClasspath may not include it
    // when resolved via runTask in this context
    val mermaidBase = struct.allProjectRefs
      .flatMap(ref => Project.getProjectForReference(ref, struct))
      .find(_.id == "mermaid")
      .map(_.base)
    val mermaidClassesDir: File = mermaidBase
      .map(_ / "target" / s"scala-$sv" / "classes")
      .getOrElse(sys.error("mermaid subproject base not found in build structure"))

    log.info(s"[MermaidDiagramGenerator] mermaid classes: $mermaidClassesDir (exists=${mermaidClassesDir.exists()})")

    val cpString = (mermaidCp :+ mermaidClassesDir).distinct.mkString(java.io.File.pathSeparator)

    log.info(s"[MermaidDiagramGenerator] Launching $mainClass ...")

    val javaHome = sys.props.get("java.home").map(h => new File(h)).getOrElse(new File("/usr"))
    val javaBin  = new File(javaHome, "bin/java").getAbsolutePath

    val cmd: Seq[String] = Seq(javaBin, "-cp", cpString, mainClass) ++ mainArgs

    val exitCode = sys.process.Process(cmd).!(new ProcessLogger {
      def out(s: => String): Unit = log.info(s"  $s")
      def err(s: => String): Unit = log.warn(s"  $s")
      def buffer[T](f: => T): T   = f
    })

    if (exitCode != 0)
      sys.error(s"[MermaidDiagramGenerator] MermaidMain exited with code $exitCode")

    // Belt and braces for #645: MermaidMain exits 1 when it extracts no types, but a run that
    // somehow reports success having written nothing is the same defect wearing a different hat.
    val written = Option(outDir.listFiles()).toSeq.flatten.filter(_.isFile).sortBy(_.getName)
    if (written.isEmpty)
      sys.error(s"[MermaidDiagramGenerator] MermaidMain exited 0 but wrote nothing to $outDir")

    log.success(s"[MermaidDiagramGenerator] Diagrams written to ${outDir.getAbsolutePath}")
    written
  }

  /** The file in `docs/diagrams` that this generator does NOT own.
    *
    * `packages.mmd` is written by `packageGraphWrite` and checked by `packageGraphCheck`; it
    * shares the directory and nothing else. Without this exclusion the check below would report
    * it as an orphan on every run.
    */
  private val notOurs: Set[String] = Set("packages.mmd")

  /** Unchanged lines shown either side of a change in the printed diff. */
  private val diffContext: Int = 3

  /** Printed diff lines per file, after which the rest is summarised. A wholesale regeneration --
    * a Scala bump, say -- can move most of a diagram, and a CI log is not the place to read it.
    */
  private val diffMaxLines: Int = 60

  /** A unified diff of two line sequences, by longest common subsequence.
    *
    * Written out rather than shelled out to `diff` so the check reads the same on every platform
    * and does not depend on a binary being on the PATH.
    *
    * The point of printing it is that the CI log should say WHAT moved, not merely that something
    * did: a diagram's drift is usually a handful of signatures, and seeing them is often enough to
    * judge the change without regenerating anything locally.
    *
    * @param committed the lines checked in.
    * @param generated the lines the build would write.
    * @param context   unchanged lines to show either side of a change.
    * @param maxLines  stop after this many lines, so a wholesale regeneration cannot flood CI.
    */
  private def unifiedDiff(committed: Seq[String], generated: Seq[String], context: Int, maxLines: Int): Seq[String] = {
    val a = committed.toArray
    val b = generated.toArray
    val (n, m) = (a.length, b.length)

    // The table is (n+1)(m+1) ints. These files are ~1100 lines, so ~6 MB; the guard is for the
    // day somebody points this at something much larger, where a diff would be unreadable anyway.
    if (n.toLong * m.toLong > 4000000L)
      return Seq(s"    (too large to diff: $n lines committed, $m generated)")

    val lcs = Array.ofDim[Int](n + 1, m + 1)
    var i = n - 1
    while (i >= 0) {
      var j = m - 1
      while (j >= 0) {
        lcs(i)(j) =
          if (a(i) == b(j)) lcs(i + 1)(j + 1) + 1
          else math.max(lcs(i + 1)(j), lcs(i)(j + 1))
        j -= 1
      }
      i -= 1
    }

    val script = scala.collection.mutable.ArrayBuffer.empty[(Char, String)]
    var x = 0
    var y = 0
    while (x < n && y < m)
      if (a(x) == b(y)) { script += ((' ', a(x))); x += 1; y += 1 }
      else if (lcs(x + 1)(y) >= lcs(x)(y + 1)) { script += (('-', a(x))); x += 1 }
      else { script += (('+', b(y))); y += 1 }
    while (x < n) { script += (('-', a(x))); x += 1 }
    while (y < m) { script += (('+', b(y))); y += 1 }

    val changed = script.indices.filter(k => script(k)._1 != ' ')
    if (changed.isEmpty) return Nil

    // Expand each change by `context` lines and merge the ranges that overlap.
    val ranges = changed
      .map(k => (math.max(0, k - context), math.min(script.length - 1, k + context)))
      .foldLeft(List.empty[(Int, Int)]) {
        case ((lo, hi) :: rest, (s, e)) if s <= hi + 1 => (lo, math.max(hi, e)) :: rest
        case (acc, r)                                  => r :: acc
      }
      .reverse

    val out = ranges.flatMap { case (lo, hi) =>
      "    @@" +: (lo to hi).map(k => s"    ${script(k)._1}${script(k)._2}")
    }
    if (out.length > maxLines) out.take(maxLines) :+ s"    ... (${out.length - maxLines} more diff lines)"
    else out
  }

  /** Compares what the generator would write against what is checked in.
    *
    * Modelled on `packageGraphCheck`, and deliberately a byte comparison: the generator is
    * idempotent and its output does not depend on the path it runs from, both measured for
    * issue #752, so anything that differs is a real change to the code the diagrams describe.
    */
  private def check(log: sbt.util.Logger, generated: Seq[File], committed: File): Unit = {
    def normalise(f: File): String = IO.read(f).replace("\r\n", "\n")

    val generatedNames = generated.map(_.getName).toSet

    val missing = generated.filterNot(g => (committed / g.getName).exists()).map(_.getName)
    val differing = generated
      .filter(g => (committed / g.getName).exists())
      .filter(g => normalise(g) != normalise(committed / g.getName))
      .map(_.getName)
    val orphans = Option(committed.listFiles()).toSeq.flatten
      .filter(_.isFile)
      .map(_.getName)
      .filter(n => n.endsWith(".mmd") || n == "index.md")
      .filterNot(notOurs)
      .filterNot(generatedNames)
      .sorted

    // `-` is what is committed, `+` is what the build would write, as `git diff` reads.
    def lines(f: File): Seq[String] = normalise(f).split("\n", -1).toSeq

    // No diff for a file that is new: every line of it is an addition, and printing a whole
    // diagram says less than its line count does.
    missing.foreach { n =>
      val size = generated.find(_.getName == n).map(g => lines(g).length).getOrElse(0)
      log.error(s"[mermaidDiagram] $n is generated but not checked in ($size lines)")
    }
    differing.foreach { n =>
      log.error(s"[mermaidDiagram] $n is out of date")
      generated.find(_.getName == n).foreach(g =>
        unifiedDiff(lines(committed / n), lines(g), diffContext, diffMaxLines).foreach(l => log.error(s"[mermaidDiagram] $l")))
    }
    orphans.foreach(n =>
      log.error(s"[mermaidDiagram] $n is checked in but no longer generated, so delete it"))

    if (missing.nonEmpty || differing.nonEmpty || orphans.nonEmpty)
      sys.error("mermaidDiagramCheck failed: run `sbt generateMermaidDiagram` and commit the result")
    else
      log.success(s"[mermaidDiagram] ${generated.size} diagrams are as generated")
  }

  override lazy val projectSettings: Seq[Setting[?]] = Seq(
    mermaidOutputDir      := baseDirectory.value / "docs" / "diagrams",
    mermaidGroups         := Map.empty,
    mermaidIncludeObjects := false,
    mermaidMembersMax     := 10,

    mermaidDiagramCheck := {
      // Every `.value` is read before the try block: sbt's task macro lifts them out of the task
      // body, and reading one inside a try or a conditional is how that goes wrong quietly.
      val log       = streams.value.log
      val groups    = mermaidGroups.value
      val inclObj   = mermaidIncludeObjects.value
      val maxMem    = mermaidMembersMax.value
      val struct    = buildStructure.value
      val refs      = thisProject.value.aggregate
      val sv        = scalaVersion.value
      val fullCp    = (Compile / fullClasspath).value.files
      val st        = state.value
      val committed = mermaidOutputDir.value

      // Generated into a temporary directory, never over the checked-in files. A check that
      // writes what it is checking passes on its second run whatever the first one found, and
      // would have destroyed the evidence in the process.
      val tmp = IO.createTemporaryDirectory
      try check(log, run(log, tmp, groups, inclObj, maxMem, struct, refs, sv, fullCp, st), committed)
      finally IO.delete(tmp)
    },

    mermaidDiagramCheck :=
      (mermaidDiagramCheck
        dependsOn (Compile / compile)
        dependsOn (LocalProject("mermaid") / Compile / compile)
        ).value,

    mermaidDiagramCheck / aggregate := false,

    generateMermaidDiagram := {
      run(
        log     = streams.value.log,
        outDir  = mermaidOutputDir.value,
        groups  = mermaidGroups.value,
        inclObj = mermaidIncludeObjects.value,
        maxMem  = mermaidMembersMax.value,
        struct  = buildStructure.value,
        refs    = thisProject.value.aggregate,
        sv      = scalaVersion.value,
        fullCp  = (Compile / fullClasspath).value.files,
        st      = state.value
      )
      () // `run` returns the files it wrote, which only `mermaidDiagramCheck` needs
    },

    // Ensure library modules and the mermaid tool are compiled first
    generateMermaidDiagram :=
      (generateMermaidDiagram
        dependsOn (Compile / compile)
        dependsOn (LocalProject("mermaid") / Compile / compile)
        ).value,

    generateMermaidDiagram / aggregate := false
  )
}