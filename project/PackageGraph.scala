import sbt._
import sbt.Keys._

import java.io.{BufferedInputStream, DataInputStream, FileInputStream}
import scala.collection.mutable

/** Measures the package-level dependency graph of the aggregated modules, writes
  * it as a Mermaid diagram, and fails the build when the cycles in it are not the
  * ones that are written down.
  *
  * WHY THIS READS BYTECODE AND NOT IMPORTS. An import list is not a dependency
  * list. The case that prompted this check was `core.mill.MillParser`, which named
  * nothing from `core.parse` or `core.inner`, yet whose compiled form carried
  * forwarders returning `core.parse.SignificantSpaceParsers$ParserOps` and
  * `core.inner.BaseRationalParser$RatioNumber$`, inherited down the parser tower.
  * Measured on 2026-12-03, the import graph had 62 edges and the compiled graph
  * 66; five of the six differences were inherited members of exactly that kind.
  * (`core.mill` was removed by #760, so that example is now a record rather than
  * something to re-run. See docs/architecture/package-dependencies.md, which keeps
  * the #652 case too -- a guard that typechecked through an implicit conversion.)
  * (The components are the same either way, but only because the missing edges
  * happen not to close a cycle, which is not something to rely on.)
  *
  * The other trap, for anyone tempted to replace this with a source scan:
  * `NumberSet` declares `C`, `N`, `Q`, `R` and `Z`, which collide with ordinary
  * type parameters. Resolving unqualified names by matching them against declared
  * names invents around fifty edges that do not exist.
  *
  * Reading class files needs no Scala 3 subprocess and no tasty-query, so unlike
  * `generateMermaidDiagram` this cannot be broken by a Scala version bump. See
  * issue #645.
  *
  * Tasks (on the root project):
  *   packageGraphReport -- print the counts, the cycles and the edges
  *   packageGraphWrite  -- (re)write mermaidOutputDir/packages.mmd
  *   packageGraphCheck  -- fail if the cycles or the diagram have moved
  */
object PackageGraph extends AutoPlugin {

  override def trigger = noTrigger

  object autoImport {
    val packageGraphReport = taskKey[Unit]("Print the package-level dependency graph")
    val packageGraphWrite = taskKey[Unit]("Write the package-dependency Mermaid diagram")
    val packageGraphCheck = taskKey[Unit]("Fail if the package cycles, or the checked-in diagram, are out of date")

    val packageGraphFile = settingKey[File]("Where the package-dependency diagram is written")
    val packageGraphPrefix = settingKey[String]("The package prefix the graph is drawn over")
    val packageGraphKnownCycles =
      settingKey[Seq[Set[String]]]("The strong components that are known and accepted, named without the prefix")
  }

  import autoImport._

  // ---------------------------------------------------------------------------
  // Class file reading
  // ---------------------------------------------------------------------------

  /** Every UTF8 constant of a class file except those that are string literals.
    *
    * String literals are excluded because a literal that happened to contain a
    * slash-separated package name would otherwise read as a dependency.
    */
  private def utf8Constants(f: File): Seq[String] = {
    val in = new DataInputStream(new BufferedInputStream(new FileInputStream(f)))
    try {
      if (in.readInt() != 0xCAFEBABE) return Nil
      in.readUnsignedShort() // minor
      in.readUnsignedShort() // major
      val count = in.readUnsignedShort()
      val utf8 = mutable.Map.empty[Int, String]
      val literals = mutable.Set.empty[Int]
      var i = 1
      while (i < count) {
        val tag = in.readUnsignedByte()
        tag match {
          case 1 => utf8(i) = in.readUTF()
          case 7 | 16 | 19 | 20 => in.skipBytes(2)
          case 8 => literals += in.readUnsignedShort()
          case 15 => in.skipBytes(3)
          case 3 | 4 | 9 | 10 | 11 | 12 | 17 | 18 => in.skipBytes(4)
          case 5 | 6 => in.skipBytes(8); i += 1 // longs and doubles take two slots
          case other => sys.error(s"$f: unknown constant pool tag $other at $i")
        }
        i += 1
      }
      (utf8 -- literals).values.toSeq
    } finally in.close()
  }

  /** The packages named anywhere in a class file's constant pool. */
  private def referencedPackages(f: File, prefix: String): Set[String] = {
    val internal = prefix.replace('.', '/')
    val re = ("(" + java.util.regex.Pattern.quote(internal) + "(?:/[A-Za-z0-9_$]+)+)").r
    val out = mutable.Set.empty[String]
    utf8Constants(f).foreach { s =>
      re.findAllMatchIn(s).foreach { m =>
        val name = m.group(1)
        val slash = name.lastIndexOf('/')
        if (slash > internal.length) out += name.substring(0, slash).replace('/', '.')
      }
    }
    out.toSet
  }

  // ---------------------------------------------------------------------------
  // The graph
  // ---------------------------------------------------------------------------

  final case class Graph(
      modules: Map[String, String], // package -> owning sbt module
      edges: Set[(String, String)],
      components: Seq[Seq[String]] // every component, in reverse topological order
  ) {
    def packages: Seq[String] = modules.keys.toSeq.sorted
    def cycles: Seq[Set[String]] = components.filter(_.size > 1).map(_.toSet)
  }

  private def build(classDirs: Seq[(String, File)], prefix: String): Graph = {
    val owner = mutable.Map.empty[String, String]
    val refs = mutable.Map.empty[String, mutable.Set[String]]
    classDirs.foreach { case (module, dir) =>
      (dir ** "*.class").get.foreach { f =>
        val rel = f.relativeTo(dir).get.getPath.replace('\\', '/').stripSuffix(".class")
        val slash = rel.lastIndexOf('/')
        if (slash > 0) {
          val pkg = rel.substring(0, slash).replace('/', '.')
          if (pkg == prefix || pkg.startsWith(prefix + ".")) {
            owner(pkg) = module
            refs.getOrElseUpdate(pkg, mutable.Set.empty) ++= referencedPackages(f, prefix)
          }
        }
      }
    }
    val known = owner.keySet.toSet
    // NOTE `refs.toSeq.flatMap`, not `refs.flatMap`. flatMap on a Map whose function yields
    // pairs builds a Map, which keeps one target per source and silently loses the rest: this
    // read 16 edges instead of 66 before the toSeq went in.
    val edges = refs.toSeq.flatMap { case (from, tos) =>
      (tos & (known - from)).map(from -> _)
    }.toSet
    Graph(owner.toMap, edges, tarjan(known, edges))
  }

  /** Strong components, in reverse topological order. Recursive, which is safe at
    * this size: there are twenty-odd packages.
    */
  private def tarjan(nodes: Set[String], edges: Set[(String, String)]): Seq[Seq[String]] = {
    val adj = edges.groupBy(_._1).map { case (k, v) => k -> v.map(_._2).toSeq.sorted }
    val index = mutable.Map.empty[String, Int]
    val low = mutable.Map.empty[String, Int]
    val stack = mutable.Stack.empty[String]
    val onStack = mutable.Set.empty[String]
    val out = mutable.ListBuffer.empty[Seq[String]]
    var next = 0

    def visit(v: String): Unit = {
      index(v) = next; low(v) = next; next += 1
      stack.push(v); onStack += v
      adj.getOrElse(v, Nil).foreach { w =>
        if (!index.contains(w)) { visit(w); low(v) = math.min(low(v), low(w)) }
        else if (onStack(w)) low(v) = math.min(low(v), index(w))
      }
      if (low(v) == index(v)) {
        val comp = mutable.ListBuffer.empty[String]
        var w = ""
        do { w = stack.pop(); onStack -= w; comp += w } while (w != v)
        out += comp.sorted.toList
      }
    }

    nodes.toSeq.sorted.foreach(v => if (!index.contains(v)) visit(v))
    out.toList
  }

  // ---------------------------------------------------------------------------
  // Rendering
  // ---------------------------------------------------------------------------

  private def render(g: Graph, prefix: String): String = {
    def short(p: String) = p.stripPrefix(prefix + ".")
    def id(p: String) = short(p).replace('.', '_')
    val inCycle: Set[String] = g.cycles.flatten.toSet
    val sb = new StringBuilder
    sb.append("flowchart LR\n")
    sb.append("  %% Auto-generated by `sbt packageGraphWrite` -- do not edit by hand.\n")
    sb.append(s"  %% ${g.packages.size} packages, ${g.edges.size} edges, ${g.cycles.size} cycles.\n")
    sb.append("  %% A thick arrow is an edge inside a cycle.\n\n")
    g.modules.values.toSeq.distinct.sorted.foreach { m =>
      val ps = g.packages.filter(p => g.modules(p) == m)
      // The subgraph needs an id of its own: a bare `subgraph parse` would collide with the
      // node of the same name, since the parse module holds the package number.parse.
      sb.append(s"""  subgraph module_$m["$m"]\n""")
      ps.foreach(p => sb.append(s"""    ${id(p)}["${short(p)}"]\n"""))
      sb.append("  end\n")
    }
    sb.append("\n")
    g.edges.toSeq.sorted.foreach { case (a, b) =>
      val cyclic = inCycle(a) && inCycle(b) && g.cycles.exists(c => c(a) && c(b))
      sb.append(s"  ${id(a)} ${if (cyclic) "==>" else "-->"} ${id(b)}\n")
    }
    if (inCycle.nonEmpty) {
      sb.append("\n  classDef cyclic fill:#fde7e7,stroke:#b03030,stroke-width:2px;\n")
      sb.append(s"  class ${inCycle.toSeq.sorted.map(id).mkString(",")} cyclic;\n")
    }
    sb.toString
  }

  private def describe(g: Graph, prefix: String): Seq[String] = {
    def short(p: String) = p.stripPrefix(prefix + ".")
    Seq(s"${g.packages.size} packages, ${g.edges.size} edges, ${g.cycles.size} non-trivial strong components") ++
      g.cycles.sortBy(c => (-c.size, c.toSeq.sorted.mkString)).map(c => "  cycle: " + c.toSeq.sorted.map(short).mkString(", ")) ++
      g.edges.toSeq.sorted.map { case (a, b) => s"  ${short(a)} -> ${short(b)}" }
  }

  // ---------------------------------------------------------------------------
  // Wiring
  // ---------------------------------------------------------------------------

  private val aggregates = ScopeFilter(inAggregates(LocalRootProject, includeRoot = false))

  private def graphTask = Def.task {
    val _ = (Compile / compile).all(aggregates).value
    // The sbt project id, not moduleName: moduleName is the Maven artifactId (number-core), and
    // the diagram wants the name the build calls the module by.
    val names = thisProject.all(aggregates).value.map(_.id)
    val dirs = (Compile / classDirectory).all(aggregates).value
    build(names.zip(dirs), packageGraphPrefix.value)
  }

  override lazy val projectSettings: Seq[Setting[_]] = Seq(
    packageGraphPrefix := "com.phasmidsoftware.number",
    packageGraphFile := baseDirectory.value / "docs" / "diagrams" / "packages.mmd",
    packageGraphKnownCycles := Nil,
    packageGraphReport := {
      val log = streams.value.log
      describe(graphTask.value, packageGraphPrefix.value).foreach(l => log.info("[packageGraph] " + l))
    },
    packageGraphWrite := {
      val g = graphTask.value
      val f = packageGraphFile.value
      IO.write(f, render(g, packageGraphPrefix.value))
      streams.value.log.success(s"[packageGraph] wrote $f (${g.packages.size} packages, ${g.edges.size} edges)")
    },
    packageGraphCheck := {
      val log = streams.value.log
      val prefix = packageGraphPrefix.value
      val g = graphTask.value
      describe(g, prefix).take(1 + g.cycles.size).foreach(l => log.info("[packageGraph] " + l))

      val found = g.cycles.map(_.map(_.stripPrefix(prefix + "."))).toSet
      val expected = packageGraphKnownCycles.value.toSet
      val appeared = (found -- expected).toSeq.map(_.toSeq.sorted.mkString("{", ", ", "}")).sorted
      val gone = (expected -- found).toSeq.map(_.toSeq.sorted.mkString("{", ", ", "}")).sorted
      appeared.foreach(c => log.error(s"[packageGraph] new package cycle: $c"))
      gone.foreach(c => log.error(s"[packageGraph] cycle no longer present, so remove it from packageGraphKnownCycles: $c"))

      val f = packageGraphFile.value
      val want = render(g, prefix)
      // Line endings are normalised so that a checkout with core.autocrlf on does not read as a
      // stale diagram.
      val stale = !f.exists() || IO.read(f).replace("\r\n", "\n") != want
      if (stale) log.error(s"[packageGraph] $f is out of date -- run `sbt packageGraphWrite`")

      if (appeared.nonEmpty || gone.nonEmpty || stale)
        sys.error("packageGraphCheck failed: see docs/architecture/package-dependencies.md")
      else
        log.success("[packageGraph] cycles and diagram are as recorded")
    },
    packageGraphReport / aggregate := false,
    packageGraphWrite / aggregate := false,
    packageGraphCheck / aggregate := false
  )
}
