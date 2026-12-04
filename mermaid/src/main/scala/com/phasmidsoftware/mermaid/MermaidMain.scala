package com.phasmidsoftware.mermaid

import tastyquery.Contexts.*
import tastyquery.Names.*
import tastyquery.Symbols.*
import tastyquery.Types.*
import tastyquery.jdk.ClasspathLoaders

import java.nio.file.{Files, Path, Paths}
import scala.util.Try

/** Entry point invoked by MermaidDiagramGenerator as a subprocess.
  *
  * args(0)       = output directory
  * args(1)       = max members per type box (limit only applies when there are concrete members)
  * args(2)       = "true"/"false" -- include objects
  * args(3)       = "true"/"false" -- explicit groups mode
  * args(4..N-1)  = "moduleName:/path/to/classes"  OR  "groupName:fqn1,fqn2,..."
  * args(N)       = "--cp"
  * args(N+1..)   = classpath entries (stdlib + dep jars)
  */
object MermaidMain {

  private val version = "0.1.3" // Total order on emitted types; distinct ids for same-named types (#650).
//  private val version = "0.1.2" // Added deprecated indicator for types, properties.
//  private val version = "0.1.1" // Changed the meaning of args(1); added more output of arguments; eliminate all names containing '$'

  def main(rawArgs: Array[String]): Unit = {
    val args = rawArgs.toSeq

    if (args.length < 4) {
      System.err.println("Usage: MermaidMain <outDir> <maxMembers> <inclObjects> <explicitGroups> [moduleOrGroup...] --cp [cpEntry...]")
      sys.exit(1)
    }
    else {
      val argumentsAsString = args.takeWhile(!_.contains("-cp")).mkString(" ")
      System.out.println(s"MermaidMain:$version args: $argumentsAsString -cp ...")
    }

    val outDir       = Paths.get(args.head)
    val maxMembers   = args(1).toInt
    val inclObjects  = args(2) == "true"
    val explicitMode = args(3) == "true"

    val cpIdx      = args.indexWhere(_ == "--cp")
    val moduleArgs = (if (cpIdx > 4) args.slice(4, cpIdx) else args.drop(4).takeWhile(_ != "--cp")).toSeq
    val cpEntries  = (if (cpIdx >= 0) args.drop(cpIdx + 1) else Seq.empty).toSeq

    val moduleEntries: Seq[(String, String)] = moduleArgs.map { arg =>
      val colon = arg.indexOf(':')
      (arg.take(colon), arg.drop(colon + 1))
    }

    val allClassesDirs: Seq[Path] =
      moduleEntries.map(_._2).flatMap { v =>
        v.split(',').map(s => Paths.get(s)).filter(p => Files.isDirectory(p))
      }.distinct

    val fullCp: List[Path] =
      (allClassesDirs ++ cpEntries.map(s => Paths.get(s)).filter(p => Files.exists(p))).distinct.toList

    // Add JDK java.base module so tasty-query can resolve java.lang.Object etc.
    val javaBase = java.nio.file.FileSystems
      .getFileSystem(java.net.URI.create("jrt:/"))
      .getPath("modules", "java.base")
    val fullCpWithJdk = (javaBase +: fullCp).distinct

    println(s"[MermaidMain] Classpath entries: ${fullCpWithJdk.size}, output: $outDir")

    // -----------------------------------------------------------------------
    // Context
    // -----------------------------------------------------------------------
    val classpath = ClasspathLoaders.read(fullCpWithJdk)
    given ctx: Context = Context.initialize(classpath)

    // -----------------------------------------------------------------------
    // Deprecated annotation class (looked up once after Context is ready)
    val deprecatedSym: Option[ClassSymbol] = Try {
      ctx.findSymbolFromRoot(List(termName("scala"), typeName("deprecated"))).asClass
    }.toOption

    def isDeprecatedSym(sym: TermOrTypeSymbol): Boolean =
      deprecatedSym.exists(d => sym.hasAnnotation(d))

    // -----------------------------------------------------------------------
    // Data model
    // -----------------------------------------------------------------------
    case class MemberInfo(signature: String, isAbstract: Boolean, isDeprecated: Boolean = false)

    case class TypeInfo(
                         fqn:        String,
                         simpleName: String,
                         kind:       String,
                         isSealed:   Boolean,
                         parentFQNs: Seq[String],
                         members:    Seq[MemberInfo],
                         moduleName: String,
                         symbol:     Option[ClassSymbol] = None,
                         isDeprecated: Boolean = false
                       )

    // -----------------------------------------------------------------------
    // Helpers
    // -----------------------------------------------------------------------

    def kindOf(cls: ClassSymbol): String = {
      if      (cls.isModuleClass)   "object"
      else if (cls.isTrait)         "trait"
      else if (cls.isAbstractClass) "abstract class"
      else if (cls.isCaseClass)     "case class"
      else                          "class"
    }

    def fqnOf(cls: ClassSymbol): String = cls.displayFullName

    val noiseNames: Set[String] = Set(
      "equals", "hashCode", "toString", "copy", "canEqual",
      "productArity", "productElement", "productIterator",
      "productPrefix", "readResolve", "writeReplace",
      "apply", "unapply", "tupled", "curried", "fromProduct",
      "<init>" // constructor noise
    )

    def typeStr(tpe: Type): String = tpe match {
      case ref: TypeRef     => ref.name.toString
      case app: AppliedType => s"${typeStr(app.tycon)}[${app.args.map { case t: Type => typeStr(t); case _ => "_" }.mkString(",")}]"
      case or: OrType       => s"${typeStr(or.first)}|${typeStr(or.second)}"
      case and: AndType     => s"${typeStr(and.first)}&${typeStr(and.second)}"
      case _: ByNameType    => "=>"
      case _                => "_"
    }

    def memberSig(sym: TermSymbol): Option[MemberInfo] = {
      if (sym.isSynthetic) return None
      val name = sym.name.toString
      if (name.startsWith("_") || name.contains("$") || noiseNames.contains(name)) return None
      val isAbs = sym.isAbstractMember
      val isVal = { val k = sym.kind; k == tastyquery.Modifiers.TermSymbolKind.Val || k == tastyquery.Modifiers.TermSymbolKind.LazyVal }
      val kw    = if (isVal) "val" else "def"
      Try {
        sym.declaredType match {
          case mt: MethodType =>
            val params = mt.paramNames.zip(mt.paramTypes)
              .map { case (n, t) => s"$n:${typeStr(t)}" }.mkString(",")
            val ret = mt.resultType match {
              case t: Type => typeStr(t)
              case _       => "_"
            }
            s"$kw $name($params) $ret"
          case pt: PolyType =>
            val ret = pt.resultType match {
              case t: Type => typeStr(t)
              case _       => "_"
            }
            s"$kw $name[..] $ret"
          case t: Type =>
            s"$kw $name ${typeStr(t)}"
          //          case _ =>
          //            s"$kw $name"
        }
      }.toOption.map(sig => MemberInfo(sig, isAbs, isDeprecatedSym(sym)))
    }

    // Convert a dotted FQN to List[Name] for findSymbolFromRoot:
    // package segments are TermNames, the final class segment is a TypeName.
    def nameParts(dotted: String): List[Name] = {
      val parts = dotted.split('.').toList
      parts.zipWithIndex.map { case (part, idx) =>
        if (idx == parts.length - 1) typeName(part)
        else termName(part)
      }
    }

    // -----------------------------------------------------------------------
    // Walk a classes directory
    // -----------------------------------------------------------------------
    val moduleClassDirs: Seq[(String, Path)] =
      if (explicitMode) {
        allClassesDirs.map(p => "explicit" -> p)
      } else {
        moduleEntries.map { case (name, path) => name -> Paths.get(path) }
          .filter { case (_, p) => Files.isDirectory(p) }
      }

    def walkDir(modName: String, classesDir: Path): Seq[TypeInfo] = {
      // NOTE sorted because Files.walk yields directory entries in whatever order the
      // filesystem gives them, and everything downstream of here inherits that order (#650).
      val tastyFiles = Files.walk(classesDir)
        .filter(p => p.toString.endsWith(".tasty"))
        .toArray.toSeq.asInstanceOf[Seq[Path]]
        .sortBy(_.toString)

      tastyFiles.flatMap { tf =>
        val rel = classesDir.relativize(tf).toString
          .replace("\\", "/").stripSuffix(".tasty").replace("/", ".")
        Try {
          ctx.findSymbolFromRoot(nameParts(rel)) match {
            case cls: ClassSymbol if !cls.isSynthetic =>
              val kind       = kindOf(cls)
              val simpleName = cls.name.toString.stripSuffix("$")
              if (!inclObjects && kind == "object") {
                None
              } else {
                val members = Try(cls.declarations(using ctx)).getOrElse(Nil)
                  .collect { case ts: TermSymbol => ts }
                  .flatMap(memberSig)
                  .sortBy(m => (!m.isAbstract, m.signature))
                Some(TypeInfo(
                  fqn        = fqnOf(cls),
                  simpleName = simpleName,
                  kind       = kind,
                  isSealed   = cls.sealedChildren(using ctx).nonEmpty,
                  parentFQNs = Seq.empty,
                  members    = members,
                  moduleName = modName,
                  symbol       = Some(cls),
                  isDeprecated = isDeprecatedSym(cls)
                ))
              }
            case _ => None
          }
        }.toOption.flatten
      }
    }

    val rawTypes  = moduleClassDirs.flatMap { case (n, p) => walkDir(n, p) }
    // NOTE this was `groupBy(_.fqn).map { case (fqn, dups) => fqn -> dups.head }`, whose result
    // is a Map, so `.values` below handed the whole rendering pipeline an order determined by
    // String hash codes. `distinctBy` keeps exactly the same element -- the first of each FQN --
    // and keeps the encounter order with it (#650).
    val distinctTypes = rawTypes.distinctBy(_.fqn)
    val knownFQNs = distinctTypes.map(_.fqn).toSet

    // Resolve parent FQNs using the saved ClassSymbol -- avoids re-lookup
    val typeInfos: Seq[TypeInfo] = distinctTypes.map { ti =>
      val parents = ti.symbol match {
        case Some(cls) =>
          Try(cls.parentClasses(using ctx).map(p => p.displayFullName).filter(knownFQNs.contains))
            .getOrElse(Seq.empty)
        case None => Seq.empty
      }
      ti.copy(parentFQNs = parents)
    }

    println(s"[MermaidMain] Extracted ${typeInfos.size} distinct types.")

    // Every symbol lookup above is wrapped in a Try whose failure is discarded, so a total
    // failure to read the TASTy files -- which is what a tasty-query too old for the compiler's
    // TASTy version produces -- is indistinguishable from a project with no types in it. Without
    // this guard the run reported success and wrote six empty diagrams over the real ones, and
    // that is how docs/diagrams went stale after the Scala 3.9.0 bump. See issue #645, and #217
    // for the same shape of bug in the test run.
    if (typeInfos.isEmpty) {
      System.err.println(
        "[MermaidMain] No types were extracted, so nothing will be written. The usual cause is a " +
          "tasty-query version that cannot read this compiler's TASTy: check that the tasty-query " +
          "dependency in build.sbt is built against scalaVersionNumber.")
      sys.exit(1)
    }

    // -----------------------------------------------------------------------
    // Reachability
    // -----------------------------------------------------------------------
    val edgeMap: Map[String, Seq[String]] = typeInfos.map(t => t.fqn -> t.parentFQNs).toMap
    val fqnToInfo: Map[String, TypeInfo]  = typeInfos.map(t => t.fqn -> t).toMap

    def reachableFrom(rootFQN: String): Set[String] = {
      val childrenOf: Map[String, Seq[String]] =
        edgeMap.toSeq
          .flatMap { case (child, parents) => parents.map(_ -> child) }
          .groupBy(_._1).map { case (k, v) => k -> v.map(_._2) }
      def dfs(fqn: String, visited: Set[String]): Set[String] = {
        if (visited.contains(fqn)) visited
        else childrenOf.getOrElse(fqn, Seq.empty).foldLeft(visited + fqn)((acc, c) => dfs(c, acc))
      }
      dfs(rootFQN, Set.empty)
    }

    // -----------------------------------------------------------------------
    // Groups
    // -----------------------------------------------------------------------
    // NOTE a Seq, not a Map, and sorted: as a Map the diagrams were written in hash order, which
    // only showed in the console log, but there is no reason for any part of this to be unordered
    // (#650).
    val diagramGroups: Seq[(String, Set[String])] = {
      if (explicitMode) {
        moduleEntries.map { case (groupName, fqnsStr) =>
          val roots    = fqnsStr.split(',').toSeq
          val resolved = typeInfos.filter(t => roots.contains(t.fqn) || roots.contains(t.simpleName)).map(_.fqn)
          groupName -> resolved.flatMap(reachableFrom).toSet
        }
      } else {
        moduleClassDirs.map { case (modName, _) =>
          // Include all types in this module; edges to parents in other modules
          // are shown if the parent is in our known set (cross-module edges)
          val modFQNs = typeInfos.filter(_.moduleName == modName).map(_.fqn).toSet
          modName -> modFQNs
        }
      }
    }.distinctBy(_._1).sortBy(_._1)

    // -----------------------------------------------------------------------
    // Render .mmd files
    // -----------------------------------------------------------------------
    Files.createDirectories(outDir)

    def stereotype(kind: String): String = kind match {
      case "trait"          => "<<trait>>"
      case "abstract class" => "<<abstract>>"
      case "object"         => "<<object>>"
      case _                => ""
    }

    def sanitise(sig: String): String =
      sig.replace("[", "~").replace("]", "~").replace("<", "").replace(">", "").take(72)

    // -----------------------------------------------------------------------
    // Node identifiers
    //
    // A Mermaid class diagram identifies a class by the name written after `class`, so two types
    // that share a simple name are ONE box: their members are merged and every edge to either of
    // them lands on that merged node. Not hypothetical here -- `expression` has three distinct
    // `Expression` traits (expr, mill and parse) and `core` has two `Fuzzy` (misc and numerical),
    // and until #650 each was drawn as a single box holding all of their members. It is the same
    // root cause as the unstable ordering: the generator identified a type by its simple name.
    //
    // A type whose simple name is unique within its diagram keeps that name, so the ordinary case
    // is untouched. The rest get the shortest suffix of their FQN that is unique in that diagram,
    // with dots as underscores: expr_Expression, mill_Expression, parse_Expression.
    def nodeIdsFor(types: Seq[TypeInfo]): Map[String, String] = {
      val countBySimpleName = types.groupBy(_.simpleName).map { case (n, ts) => n -> ts.size }
      val segments          = types.map(t => t.fqn -> t.fqn.split('.').toSeq).toMap
      types.map { t =>
        val id =
          if (countBySimpleName.getOrElse(t.simpleName, 0) <= 1) t.simpleName
          else {
            val parts = segments(t.fqn)
            (1 to parts.size)
              .map(n => parts.takeRight(n))
              .find(suffix => types.count(o => segments(o.fqn).endsWith(suffix)) == 1)
              .getOrElse(parts)
              .mkString("_")
          }
        t.fqn -> id
      }.toMap
    }

    val typeInDiagrams = scala.collection.mutable.Map[String, List[String]]().withDefaultValue(Nil)

    diagramGroups.foreach { case (diagName, fqns) =>
      // NOTE sorted by (simpleName, fqn), where it used to be by simpleName alone. sortBy is
      // stable, so a key that is not total leaves tied elements in the order of the input -- and
      // the input is a Set, whose iteration order moves when unrelated types are added or
      // removed. That is how deleting two methods from ExpressionMatchers swapped two Expression
      // blocks and churned 32 lines of expression.mmd (#650). The FQN is unique, so it breaks
      // every tie; leading with the simple name keeps the alphabetical layout these files have
      // always had, which is why this change moves so few lines.
      val included     = fqns.flatMap(fqnToInfo.get).toSeq.sortBy(t => (t.simpleName, t.fqn))
      val includedFQNs = included.map(_.fqn).toSet
      val edgePairs    = included.flatMap { t =>
        // Include edges to parents in other modules too, as long as we know about them
        t.parentFQNs.filter(fqnToInfo.contains).map(p => (p, t.fqn))
      }.distinct

      // Parent nodes referenced by edges but not in this module's diagram. Computed here, rather
      // than after the class blocks are written, so that the node identifiers below can be made
      // unique across everything the file mentions.
      val referencedParentFQNs = edgePairs.map(_._1).toSet -- includedFQNs
      val extraNodes = referencedParentFQNs.flatMap(fqnToInfo.get).toSeq.sortBy(t => (t.simpleName, t.fqn))

      val idOf = nodeIdsFor(included ++ extraNodes)
      def nodeId(t: TypeInfo): String = idOf.getOrElse(t.fqn, t.simpleName)

      val sb = new StringBuilder
      sb.append("classDiagram\n")
      sb.append(s"  %% $diagName -- auto-generated by MermaidMain, do not edit\n\n")

      included.foreach { t =>
        val st      = stereotype(t.kind)
        val members = t.members
        val id      = nodeId(t)
        if (id != t.simpleName) sb.append(s"  %% ${t.fqn}\n")
        sb.append(s"  class $id")
        if (st.nonEmpty || members.nonEmpty) {
          sb.append(" {\n")
          if (st.nonEmpty) sb.append(s"    $st\n")
          if (t.isDeprecated) sb.append("    <<deprecated>>\n")
          val abstractMembers = members.filter(_.isAbstract)
          val concreteMembers = members.filterNot(_.isAbstract)
          val concreteToShow = concreteMembers.take((maxMembers - abstractMembers.size).max(0))
          val toShow = abstractMembers ++ concreteToShow
          toShow.foreach { m =>
            val vis = if (m.isAbstract) "+" else "-"
            val dep = if (m.isDeprecated) "[D] " else ""
            sb.append(s"    $vis$dep${sanitise(m.signature)}\n")
          }
          val hidden = concreteMembers.size - concreteToShow.size
          if (hidden > 0) {
            val hiddenDeprecated = concreteMembers.dropRight(concreteToShow.size).count(_.isDeprecated)
            val depNote = if (hiddenDeprecated > 0) s", $hiddenDeprecated deprecated" else ""
            sb.append(s"    ...($hidden more$depNote)\n")
          }
          sb.append("  }\n")
        } else {
          sb.append("\n")
        }
        // NOTE keyed by FQN, not by simple name: three distinct Expression traits used to share
        // one entry, so the index said each of them appeared in every diagram any of them did.
        typeInDiagrams(t.fqn) = diagName :: typeInDiagrams(t.fqn)
      }

      // Emit extra parent nodes (without members, just the stereotype)
      if (extraNodes.nonEmpty) {
        sb.append("  %% cross-module parents\n")
        extraNodes.foreach { t =>
          val st = stereotype(t.kind)
          val id = nodeId(t)
          if (id != t.simpleName) sb.append(s"  %% ${t.fqn}\n")
          sb.append(s"  class $id")
          if (st.nonEmpty) {
            sb.append(s" {\n    $st\n  }\n")
          } else {
            sb.append("\n")
          }
        }
      }


      sb.append("\n")
      // NOTE the edge order follows `included`, which is now totally ordered, so it is
      // deterministic without a sort of its own. Both endpoints go through `nodeId`: writing the
      // simple name here would have pointed every edge at the merged box.
      edgePairs.foreach { case (pFQN, cFQN) =>
        val p = fqnToInfo.get(pFQN).map(nodeId).getOrElse(pFQN.split('.').last)
        val c = fqnToInfo.get(cFQN).map(nodeId).getOrElse(cFQN.split('.').last)
        sb.append(s"  $p <|-- $c\n")
      }

      val outFile = outDir.resolve(s"$diagName.mmd")
      Files.writeString(outFile, sb.toString())
      println(s"[MermaidMain] $diagName.mmd  (${included.size} types, ${edgePairs.size} edges)")
    }

    // -----------------------------------------------------------------------
    // Write index.md
    // -----------------------------------------------------------------------
    val idx = new StringBuilder
    idx.append("# Type index\n\n_Auto-generated by MermaidMain -- do not edit._\n\n")
    idx.append("| Type | Kind | Module | Diagrams |\n")
    idx.append("|------|------|--------|----------|\n")
    typeInfos.sortBy(t => (t.simpleName, t.fqn)).foreach { t =>
      val links = typeInDiagrams(t.fqn).distinct.sorted.map(d => s"[$d]($d.mmd)").mkString(", ")
      idx.append(s"| `${t.simpleName}` | ${t.kind} | ${t.moduleName} | $links |\n")
    }
    Files.writeString(outDir.resolve("index.md"), idx.toString())
    println(s"[MermaidMain] index.md written (${typeInfos.size} types)")
  }
}