package com.phasmidsoftware.number.worksheets

import dotty.tools.repl.ReplDriver
import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/**
  * Runs every worksheet through the Scala 3 REPL and records what it prints (#972).
  *
  * The REPL prints each value the way IntelliJ's worksheet panel does, for example
  * `val res4: String = "2670.7725±0.25%"`. The transcript of a worksheet is those lines, with
  * anything that varies from run to run (a lambda's class name, an identity hash code, the
  * REPL's line-wrapper names) replaced by a fixed token. The transcripts are committed under
  * `docs/worksheets`, so a change that alters what a worksheet prints shows up as a diff in the
  * pull request that causes it.
  *
  * Run by `sbt generateWorksheetTranscripts` (mode `write`) and `sbt worksheetTranscriptCheck`
  * (mode `check`), in a forked JVM whose working directory is the repository root and whose
  * classpath is the REPL's classpath too.
  */
object WorksheetTranscripts:

  /**
    * Worksheets that are not transcribed, each with the reason.
    * A worksheet named here is still compiled by the worksheets module.
    */
  val excluded: Map[String, String] = Map(
    "piWorksheet" -> "a Monte Carlo estimate: random, and about 100 seconds long",
    "Flog template" -> "uses Flog, which is not on the published classpath (#868)"
  )

  /** Where the transcripts are committed, relative to the repository root. */
  val transcriptDirectory: Path = Paths.get("docs", "worksheets")

  def main(args: Array[String]): Unit =
    val mode = args.headOption.getOrElse("check")
    val repo = Paths.get("").toAbsolutePath
    val worksheets = findWorksheets(repo)
    // NOTE the guard: a search that finds nothing would otherwise write nothing and pass (#217).
    if worksheets.isEmpty then fail(s"no .sc worksheets found under $repo")
    val transcripts = worksheets.map(w => nameOf(w) -> transcribe(w))
    mode match
      case "write" => write(repo.resolve(transcriptDirectory), transcripts)
      case "check" => check(repo.resolve(transcriptDirectory), transcripts)
      case other => fail(s"unknown mode $other: expected write or check")

  /**
    * Every `.sc` file under `repo`, outside any `target` directory, less the excluded ones,
    * in path order.
    */
  def findWorksheets(repo: Path): Seq[Path] =
    Using.resource(Files.walk(repo)) { stream =>
      stream.iterator().asScala
        .filter(p => p.toString.endsWith(".sc") && Files.isRegularFile(p))
        .filterNot(p => repo.relativize(p).iterator().asScala.exists(_.toString == "target"))
        .filterNot(p => excluded.contains(nameOf(p)))
        .toSeq
        .sortBy(_.toString)
    }

  def nameOf(worksheet: Path): String = worksheet.getFileName.toString.stripSuffix(".sc")

  /**
    * The transcript of one worksheet: the lines the REPL prints for it, normalized.
    * A fresh REPL is used for each worksheet, so that no definition leaks from one to the next.
    */
  def transcribe(worksheet: Path): String =
    val bytes = ByteArrayOutputStream()
    val out = PrintStream(bytes, true, UTF_8)
    val settings = Array("-usejavacp", "-color:never")
    val driver = ReplDriver(settings, out, None)
    driver.run(Files.readString(worksheet, UTF_8))(using driver.initialState)
    out.flush()
    normalize(bytes.toString(UTF_8))

  /**
    * Removes what varies from run to run, and what is not a value:
    * - ANSI escapes, in case colour is ever on;
    * - a function value, which prints as its synthetic class name and hash, `Lambda/0x…@…`:
    *   it becomes `<function>`;
    * - an identity hash code after `@`;
    * - the REPL's wrapper names, `rs$line$7`;
    * - trailing spaces and blank lines.
    */
  def normalize(raw: String): String =
    raw.linesIterator
      .map(_.replaceAll("\u001b\\[[0-9;]*m", ""))
      .map(_.replaceAll("""[\w$.]*Lambda[$/][0-9A-Za-z/$]*(@[0-9a-f]+)?""", "<function>"))
      .map(_.replaceAll("""@[0-9a-f]{4,16}\b""", "@<hash>"))
      .map(_.replaceAll("""rs\$line\$\d+""", "rs\\$line"))
      .map(_.replaceAll("\\s+$", ""))
      .filter(_.nonEmpty)
      .mkString("", "\n", "\n")

  def write(directory: Path, transcripts: Seq[(String, String)]): Unit =
    Files.createDirectories(directory)
    val names = transcripts.map(_._1).toSet
    transcripts.foreach { case (name, text) => Files.writeString(directory.resolve(s"$name.txt"), text, UTF_8) }
    committed(directory).filterNot(names).foreach(n => Files.delete(directory.resolve(s"$n.txt")))
    println(s"[worksheetTranscripts] wrote ${transcripts.size} transcripts to $directory")

  def check(directory: Path, transcripts: Seq[(String, String)]): Unit =
    val names = transcripts.map(_._1).toSet
    val problems =
      transcripts.flatMap { case (name, text) =>
        val file = directory.resolve(s"$name.txt")
        if !Files.exists(file) then Seq(s"$name: transcript is generated but not committed")
        else firstDifference(Files.readString(file, UTF_8), text).map(d => s"$name: $d").toSeq
      } ++ committed(directory).filterNot(names).map(n => s"$n: transcript is committed but no worksheet produces it, so delete it")
    if problems.isEmpty then println(s"[worksheetTranscripts] ${transcripts.size} transcripts are as committed")
    else
      problems.foreach(p => System.err.println(s"[worksheetTranscripts] $p"))
      fail("worksheetTranscriptCheck failed: run sbt generateWorksheetTranscripts, read the diff, and commit it if it is right")

  /** The names of the transcripts committed in `directory`. */
  def committed(directory: Path): Seq[String] =
    if !Files.isDirectory(directory) then Nil
    else Using.resource(Files.list(directory))(_.iterator().asScala.map(_.getFileName.toString).filter(_.endsWith(".txt")).map(_.stripSuffix(".txt")).toSeq)

  /** The first line at which `expected` and `actual` differ, if they differ. */
  def firstDifference(expected: String, actual: String): Option[String] =
    val e = expected.linesIterator.toVector
    val a = actual.linesIterator.toVector
    (0 until math.max(e.size, a.size)).find(i => e.lift(i) != a.lift(i)).map { i =>
      s"line ${i + 1} was ${e.lift(i).fold("(end)")(s => s"\"$s\"")}, now ${a.lift(i).fold("(end)")(s => s"\"$s\"")}"
    }

  def fail(message: String): Nothing =
    System.err.println(message)
    sys.exit(1)
