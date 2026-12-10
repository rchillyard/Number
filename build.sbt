// build.sbt for the Number project

// MimaPlugin auto-imports ProblemFilters but not the problem types it is parameterised on.
import com.typesafe.tools.mima.core._

ThisBuild / organization := "com.phasmidsoftware"

// NOTE 1.13.0, not 1.12.1: `algebra.eager.Real` now holds its value as a `Rational`, which is a
// binary break, and pvp does not let a patch release break. See docs/HISTORY.md and the filters
// in `mimaSettings`.
ThisBuild / version := "1.13.0"

val scalaVersionNumber = "3.9.0" // the current LTS
val catsVersion = "2.13.0"
val scalaTestVersion = "3.2.20"
val scalaCheckVersion = "1.20.0"
val scalaParserCombinatorsVersion = "2.5.0"
val apacheCommonsVersion = "3.6.1"
val matchersVersion = "1.1.1"
val flogVersion = "1.1.0"
val logbackClassicVersion = "1.6.8"
val configVersion = "1.4.10"
val jupiterVersion = "6.1.3"
// Must match the sbt-jupiter-interface plugin in project/plugins.sbt.
val jupiterInterfaceVersion = "0.20.0"

// The last version published to Maven Central, which MiMa checks each publishable module against.
// Move it on after each release.
val previousRelease = "1.12.0"

ThisBuild / libraryDependencies ++= Seq(
  "org.scalatest" %% "scalatest" % scalaTestVersion % Test,
  "com.typesafe" % "config" % configVersion,
  // NOTE Test, not Runtime: a library must not publish a logging backend onto its users' classpath.
  "ch.qos.logback" % "logback-classic" % logbackClassicVersion % Test
)

// CONSIDER removing this (for performance reasons) if publishLocal runs fine without it.
Global / concurrentRestrictions += Tags.limitAll(1)

// ============================================================================
// COMPILER OPTIONS
// ============================================================================

// The compiler options that all the Phasmid libraries share.
// -Werror: warnings fail the build.
ThisBuild / scalacOptions ++= Seq(
  "-encoding", "UTF-8",
  "-deprecation",
  "-feature",
  "-unchecked",
  "-Wunused:all",
  "-Wvalue-discard",
  "-Wnonunit-statement",
  "-Werror"
)
// Tests may use a value as a statement (for example, in a matcher), so each project's tests skip -Wnonunit-statement.
lazy val testScalacOptions = Test / scalacOptions ~= (_.filterNot(_ == "-Wnonunit-statement"))

// NOTE on test selection, kept because getting this wrong is invisible. Every test here runs in
// every environment: there is no tag exclusion and CI uses a plain `sbt test`. If a tag filter
// is ever wanted, it must be scoped to its framework with
// Tests.Argument(TestFrameworks.ScalaTest, ...) and NOT given on a command line as
// `testOnly -- -l SomeTag`. sbt hands everything after `--` to EVERY test framework on the
// classpath, and the JUnit interface answers an unrecognised selector by running none of the 140
// Java tests in core -- silently, with no run line, no skip count and exit code 0. That is what
// issue #217 was.

// ============================================================================
// AGGREGATED TEST TOTAL
// ============================================================================

// `sbt test` reports a summary per module and no overall total, because `test` is defined per
// project and returns Unit -- aggregation runs it once per module and each run logs its own
// counts through testResultLogger, so there is nothing to add up. On a six-module build that
// means six "All tests passed" blocks and arithmetic by hand.
//
// Test / executeTests is the task underneath `test` and does return a value, so collecting one
// per aggregated module and folding gives a single figure. See issue #223.
lazy val testAll = taskKey[Unit]("Run every aggregated module's tests and report one grand total")

testAll := {
  val log = streams.value.log
  val outputs = (Test / executeTests).all(ScopeFilter(inAggregates(LocalRootProject))).value
  val total = outputs.flatMap(_.events.values).foldLeft(SuiteResult.Empty)(_ + _)
  // The per-module summaries, which restore the detail that `test` would have logged through
  // testResultLogger -- executeTests does not run it.
  //
  // NOTE these do NOT account for every test. ScalaTest and ScalaCheck emit a summary; NEITHER
  // JUnit interface does -- measured on 2026-11-19 for com.novocode % junit-interface % 0.11 and
  // again for com.github.sbt.junit % jupiter-interface % 0.19.0 on the issue #218 branch, both
  // yielding only ScalaTest and ScalaCheck entries. So core's 140 Java tests appear in no line
  // below and only in the TOTAL, which is derived from the events rather than the summaries:
  // the summaries add up to 3941 against a total of 4081, before and after that migration.
  //
  // The TOTAL is therefore the only figure that would notice the Java tests silently ceasing to
  // run, which is what issue #217 was. Do not read the summaries as a complete breakdown.
  outputs.flatMap(_.summaries).filter(_.summaryText.nonEmpty).foreach(s => log.info(s"  ${s.name}: ${s.summaryText}"))
  log.info(
    s"TOTAL over ${outputs.size} modules: ${total.passedCount} passed, ${total.failureCount} failed, " +
      s"${total.errorCount} errors, ${total.skippedCount} skipped, ${total.ignoredCount} ignored, " +
      s"${total.canceledCount} canceled, ${total.pendingCount} pending")
  // executeTests does NOT fail the build -- that is `test`'s job -- so without this a red suite
  // exits 0.
  val bad = total.failureCount + total.errorCount
  if (bad > 0) sys.error(s"$bad test(s) did not pass")
}

// ============================================================================
// BINARY COMPATIBILITY (MiMa)
// ============================================================================

// MiMa checks each published module's bytecode against the last release, which is what makes the
// pvp versionScheme in publish.sbt mean something: a patch release must be binary compatible, and
// a minor release may break with a release note and a filter in `mimaSettings`.
//
// NOTE `moduleName.value`, never `name.value`. moduleName is the Maven artifactId; name is the
// display name, and the two differ wherever a project's name is capitalised. They are identical
// here (each module's build.sbt sets a lowercase, hyphenated name), but the rule is the same
// across all the Phasmid libraries, so the snippet stays correct if a name is ever capitalised.
lazy val mimaSettings = Seq(
  mimaPreviousArtifacts := Set(organization.value %% moduleName.value % previousRelease),
  // Number keeps its filters here rather than in src/main/mima-filters/, so retiring them leaves
  // no empty directory behind -- unlike Gryphon, where deleting the last filters file removed the
  // directory from the repository, git not tracking empty directories.
  //
  // 1.13.0's breaks. Every line below is copied verbatim from MiMa's own failing output, as the
  // note that stood here said to: a filter that does not match is silent, so a hand-written one
  // looks like it worked until the break resurfaces.
  //
  // Two groups. First, `algebra.eager.Real` holds its value as a `Rational` rather than a
  // `Double` (#689), so the case class's constructor, `value`, `copy`, `_1` and `apply` change
  // shape -- seven problems, all in number-algebra. Second, the breaking sweep this window was
  // held open for: the fourteen members deprecated in 1.11.0 and earlier, the dead
  // `Rational.exceedsPrecision`, `NumberSet.isMemberOfSuperSet` (#682), and the two renames
  // #268 and #340, the two single-argument `log`s that computed a natural logarithm (#234), and
  // `Stack` becoming `ListMill` in both mill packages (#286).
  // 65 problems across number-core (29), number-algebra (18) and number-expression (18); parse,
  // dimensions and top are untouched.
  //
  // RETIRE THESE WHOLE once previousRelease passes 1.13.0. That is the standing post-release
  // step: a filter kept past the release it was written for silently excuses the same break
  // happening again. 1.12.0's filters were retired exactly so.
  mimaBinaryIssueFilters ++= Seq(
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.Real.this(Double,scala.Option,scala.Option)Unit"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.Real.value()Double"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.Real.copy(Double,scala.Option,scala.Option)com.phasmidsoftware.number.algebra.eager.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.Real.copy$default$1()Double"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.Real._1()Double"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.Real.apply(Double,scala.Option,scala.Option)com.phasmidsoftware.number.algebra.eager.Real"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.Real.<init>$default$3(Double,scala.Option)scala.Option"),

    // number-core (29 in all: 22 here, then the renames below)
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.AnyContext.factorQualifies(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.CoreContext.factorQualifies(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.inner.Factor$package"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.inner.Factor$package$"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.ImpossibleContext.factorQualifies(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.^(Int)com.phasmidsoftware.number.core.inner.Rational"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.exceedsPrecision(scala.Option)Boolean"),
    // NOTE renamed to `renderLossless` by #745: *exact* means "carries no fuzz" everywhere else in
    // this library, and a Rational is always exact in that sense, so the old name described the
    // rendering in a word reserved for the value.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.renderExact()java.lang.String"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.RestrictedContext.factorQualifies(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.maybeFactor()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.BaseNumberParser.factor()scala.util.parsing.combinator.Parsers#Parser"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.C.isMemberOfSuperSet(com.phasmidsoftware.number.core.numerical.NumberLike)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.GeneralNumber.maybeFactor()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.GeneralNumber.factor()com.phasmidsoftware.number.core.inner.Representation"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.GeneralNumber.alignFactors(com.phasmidsoftware.number.core.numerical.Number)scala.Tuple2"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.N.isMemberOfSuperSet(com.phasmidsoftware.number.core.numerical.NumberLike)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Number.factor()com.phasmidsoftware.number.core.inner.Representation"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.NumberLike.maybeFactor()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.NumberSet.isMemberOfSuperSet(com.phasmidsoftware.number.core.numerical.NumberLike)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Q.isMemberOfSuperSet(com.phasmidsoftware.number.core.numerical.NumberLike)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.R.isMemberOfSuperSet(com.phasmidsoftware.number.core.numerical.NumberLike)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Real.maybeFactor()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Z.isMemberOfSuperSet(com.phasmidsoftware.number.core.numerical.NumberLike)Boolean"),
    // number-core, the 1.13.0 renames (3): MonadicOperationLog -> MonadicOperationLn (#268) and
    // GeneralNumber.alignTypes -> alignValueTypes (#340). The NEW names are additions, which MiMa
    // does not flag; only the old ones going away is a break.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.inner.MonadicOperationLog"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.inner.MonadicOperationLog$"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.GeneralNumber.alignTypes(com.phasmidsoftware.number.core.numerical.Number)scala.Tuple2"),
    // number-core, the two logs that meant ln (#234). Both are single-argument and both compute a
    // natural logarithm; the two-argument `log(x, b)` members are log to a base and keep their name.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.MathFunctions.log(Double)scala.util.Try"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Number.log(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Field"),
    // number-expression, the OTHER half of #286: push, pop, isEmpty and iterator are declared
    // once on `core.misc.Stack[A]`, which Mill implements. Adding a supertype is an addition and
    // MiMa passes `pop` and `isEmpty` without comment, but `push` erases to `push(Object)Stack`
    // on the new trait and to `push(Item)Mill` on the old one, so MiMa sees a new abstract method
    // arriving by inheritance; and `iterator`, moving up to a trait that defines it concretely,
    // takes its mixin forwarder with it. Both reach only somebody who wrote their OWN
    // implementation of Mill against 1.12.0 and did not go through ListMill or Empty: the
    // library's own classes get what they need from the compiler.
    // NOTE the matching CoreMill filters are gone, along with the `core.mill` ones for the #286
    // rename: #760 removed that package outright, so every one of its classes is a
    // MissingClassProblem now and the finer-grained filters it needed are subsumed below.
    ProblemFilters.exclude[InheritedNewAbstractMethodProblem]("com.phasmidsoftware.number.expression.mill.Mill.push(java.lang.Object)com.phasmidsoftware.number.core.misc.Stack"),
    ProblemFilters.exclude[NewMixinForwarderProblem]("com.phasmidsoftware.number.expression.mill.Mill.iterator()scala.collection.Iterator"),
    // number-core, the whole of `core.mill`, removed by #760 (72 classes, every one a
    // MissingClassProblem and nothing else). That they are ALL MissingClassProblem is the
    // measurement that says the removal is self-contained: no surviving signature anywhere
    // named a `core.mill` type, and number-expression reports nothing at all. Taken verbatim
    // from MiMa's own output, and retired whole once previousRelease passes 1.13.0.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Add"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Add$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.BaseMillParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.BaseMillParser$AnadicTerm"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.BaseMillParser$AnadicTerm$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.BaseMillParser$MonadicTerm"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.BaseMillParser$MonadicTerm$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.BaseMillParser$Term"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Chs"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Chs$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Close"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Close$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Clr"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Clr$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.CoreMill"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.CoreMill$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.CoreMillExpression"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.CoreMillExpression$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.CoreMillItem"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.CoreMillItem$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Cos"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Cos$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Divide"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Divide$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Dyadic"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Dyadic$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Dyadic$DyadicOrdering$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.DyadicExpression"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.DyadicExpression$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Empty"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Empty$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Exponent"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Exponent$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Expr"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Expr$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Inv"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Inv$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Ln"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Ln$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.MillException"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.MillException$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.MillParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.MillParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Monadic"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.MonadicExpression"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.MonadicExpression$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Multiply"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Multiply$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Noop"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Noop$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Open"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Open$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Power"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Power$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.ShuntingYardParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.ShuntingYardParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.ShuntingYardParser$InfixToken"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.ShuntingYardParser$InfixToken$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.ShuntingYardParser$ShuntingYard"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.ShuntingYardParser$ShuntingYard$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Sin"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Sin$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Sqrt"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Sqrt$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Stack"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Stack$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Subtract"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Subtract$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Swap"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.Swap$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.TerminalExpression"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.mill.TerminalExpression$"),
    // number-core, the two dead Fuzziness instances removed by #704 (4: each appears twice, once
    // on the CatsKernelInstances trait and once on the CatsKernel object that mixes it in). A
    // `Fuzziness` carries no value to be relative to, so an absolute and a relative fuzz cannot be
    // compared at that type at all, which is why neither could be repaired where it stood.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.cats.CatsKernel.fuzzEq()cats.kernel.Eq"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.cats.CatsKernel.fuzzPartialOrder()cats.kernel.PartialOrder"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.cats.CatsKernelInstances.fuzzEq()cats.kernel.Eq"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.cats.CatsKernelInstances.fuzzPartialOrder()cats.kernel.PartialOrder"),
    // number-core, Trapezoid made scale-free by #712 (9). It was `Trapezoid(a, b)`, two absolute
    // half-widths, and is now `Trapezoid(ratio)`, the pure ratio `a / b`, with every method taking
    // the scale as the parameter `l` exactly as Box and Gaussian already did. A shape that carried
    // its own scale had to be rescaled by hand wherever a magnitude was rescaled, and four sites
    // rescaled the magnitude while none rescaled the shape. Build one with `Trapezoid.ofHalfWidths`
    // and read the half-widths back with `halfWidths(l)`.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Trapezoid.this(Double,Double)Unit"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Trapezoid.a()Double"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Trapezoid.b()Double"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Trapezoid.sigma()Double"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Trapezoid.toGaussianAbsolute(com.phasmidsoftware.number.core.inner.HasValue)java.lang.Object"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Trapezoid.copy(Double,Double)com.phasmidsoftware.number.core.inner.Trapezoid"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Trapezoid.copy$default$2()Double"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Trapezoid._2()Double"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Trapezoid.apply(Double,Double)com.phasmidsoftware.number.core.inner.Trapezoid"),
    // number-core, #706 (1). `simpleDoubleFuzzFactor` was sqrt(2), and `applyRules` Rule 1 applied
    // it to the larger of two magnitudes whatever their ratio. Rule 1 now combines the two in
    // quadrature, which is what sqrt(2) was standing in for in the equal case, so the constant has
    // no caller left and goes with the rule it served.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Fuzziness.simpleDoubleFuzzFactor()Double"),
    // number-algebra (18)
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.AnyContext.factorQualifies(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.ImpossibleContext.factorQualifies(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.RestrictedContext.factorQualifies(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.RestrictedContext.factor()com.phasmidsoftware.number.core.inner.Representation"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.Valuable.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Angle.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Complex.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Complex.maybeFactor()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Exponential.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.InversePower.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.LinearSolution.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.NatZero.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.NoScalar.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.QuadraticSolution.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.RationalNumber.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Real.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Succ.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.WholeNumber.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    // number-expression (18)
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.AbstractRoot.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.AbstractTranscendental.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Aggregate.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.BinaryFunction.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.expr.ETranscendental"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.expr.ETranscendental$"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Euler.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Expression.apply(java.lang.String)com.phasmidsoftware.number.expression.expr.Expression"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Noop.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.expr.PiTranscendental"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.expr.PiTranscendental$"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.UniFunction.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.ValueExpression.maybeFactor(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.parse.MillParser.factor()scala.util.parsing.combinator.Parsers#Parser"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.parse.ShuntingYardParser.factor()scala.util.parsing.combinator.Parsers#Parser"),
    // number-expression, #728: `QuadraticEquation.phiApprox` was a 104-place decimal standing in
    // for φ, which `Eager.phi` holds exactly. Its only test asserted the type and not the value.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.algebraic.QuadraticEquation.phiApprox"),
    // number-expression, the ListMill rename (2): the other half of the pair below.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Stack"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Stack$"),
    // #746 (39): `core.numerical.Real` is `RealField` now, so that the two `Real` types
    // stop colliding. Taken verbatim from MiMa's own output. Most of these are not the class
    // itself but every signature that NAMED it -- all 24 `Constants` members, `Field.atan`
    // and `BaseComplex.atan` -- which is the measure of how far a public type name reaches.
    // The two in number-algebra are `eager.Real.apply` and `convertFromOldReal`, the latter
    // renamed `convertFromRealField` here because its old name only parsed while the
    // collision stood.
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.atan(com.phasmidsoftware.number.core.numerical.Real)com.phasmidsoftware.number.core.numerical.Field"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.one()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.two()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.three()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.ten()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.half()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.zero()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.infinity()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.negInfinity()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.pi()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.twoPi()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.piBy2()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.piBy4()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.piBy3()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.𝛑()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.e()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.i()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.gamma()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.G()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.alpha()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.avagadro()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.boltzmann()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.planck()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.c()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Constants.mu()com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.Field.atan(com.phasmidsoftware.number.core.numerical.Real)com.phasmidsoftware.number.core.numerical.Field"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Field.atan(com.phasmidsoftware.number.core.numerical.RealField)com.phasmidsoftware.number.core.numerical.Field"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Real$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Real$NaN$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Real$RealIsFractional"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Real$RealIsFractional$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Real$RealIsNumeric"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Real$RealIsOrdering"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Real$RealIsOrdering$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Real$RealOps"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.Real.apply(com.phasmidsoftware.number.core.numerical.Real)com.phasmidsoftware.number.algebra.eager.Real"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.Real.convertFromOldReal(com.phasmidsoftware.number.core.numerical.Real)com.phasmidsoftware.number.algebra.eager.Real"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Real.convertFromOldReal(com.phasmidsoftware.number.core.numerical.Real)com.phasmidsoftware.number.algebra.eager.Real"),
    // #744 (1): the double-precision quantities move out of the `core.inner` package object,
    // the IEEE 754 facts to `IEEE754` and this library's choices to `Fuzziness`. Only ONE
    // filter is needed, which is itself the measure of how new the other two are:
    // `UnitRoundoff` and `MinimumStatableFuzz` were both added after 1.12.0, so removing them
    // breaks nothing that 1.12.0 could have called.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.package.DoublePrecisionTolerance()Double"),
    // #732 (1): `object InversePower` declared TWO Show[InversePower] instances -- an anonymous
    // `given` and an `implicit val showInversePower` -- which made `summon[Show[InversePower]]`
    // ambiguous and so unusable. They are merged into one NAMED given, and that is why there is
    // only one filter: `showInversePower()` keeps the signature the `implicit val` had, and the
    // anonymous one, which is the member nothing could name, is the only thing that goes.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.InversePower.given_Show_InversePower()cats.Show"),
    // #750 (5): Rule 1's floor becomes relative, so `Fuzziness.*` has to be told the value it is
    // working at. Note the contrast with #744 above: there, opaque types broke every SOURCE caller
    // and MiMa saw nothing, because `RelativeTolerance` erases to `double`. Here the erasure is
    // what breaks -- an extra `Double` parameter on the abstract `*`, and the loss of the constant
    // `doublePrecisionFloor` that the new `precisionFloorAt(value)` replaces. The open 1.13.0
    // window pays for both.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.AbsoluteFuzz.*(com.phasmidsoftware.number.core.inner.Fuzziness,Boolean)com.phasmidsoftware.number.core.inner.Fuzziness"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Fuzziness.*(com.phasmidsoftware.number.core.inner.Fuzziness,Boolean)com.phasmidsoftware.number.core.inner.Fuzziness"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Fuzziness.*(com.phasmidsoftware.number.core.inner.Fuzziness,Boolean,Double)com.phasmidsoftware.number.core.inner.Fuzziness"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Fuzziness.doublePrecisionFloor()Double"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.RelativeFuzz.*(com.phasmidsoftware.number.core.inner.Fuzziness,Boolean)com.phasmidsoftware.number.core.inner.Fuzziness"),
    // #755 (7): `algebra` declared the #732 rule once per type, seven times, each of them
    // `Show.show(_.render)` written out again. They are replaced by one parameterized given in
    // `Renderable`'s companion. SEVEN and not eight: `InversePower.given_Show_InversePower()` is
    // already filtered above, by #732, which removed it. The addition costs nothing, because
    // `object Renderable` is an object and not a trait a caller can implement.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Angle.showAngle()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Exponential.showLogarithm()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.InversePower.showInversePower()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.NaturalExponential.given_Show_NaturalExponential()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.RationalNumber.showRationalNumber()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Real.showFuzzyNumber()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.WholeNumber.showWholeNumber()cats.Show"),
    // #757 (10): the same collapse for `core`. TEN and not the five instances removed, because
    // each is declared on the TRAIT `CatsKernelInstances` and inherited by the OBJECT
    // `CatsKernel` that mixes it in, and MiMa counts both -- which is the measure of what a
    // public trait of instances costs when you take one away. The issue said the count was "not
    // obviously five"; it is twice five.
    //
    // `showNumberLike` itself changes shape here, from `Show[NumberLike]` to a parameterized
    // `[A <: NumberLike]`, and MiMa reports NOTHING for it: type parameters erase, so the method
    // is `showNumberLike()cats.Show` either way. Same blind spot as #744's opaque types, and the
    // same warning -- this one breaks no SOURCE caller either, since an instance is summoned and
    // not named.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.cats.CatsKernel.exactNumberShow()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.cats.CatsKernel.numberShow()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.cats.CatsKernel.realShow()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.cats.CatsKernel.fieldShow()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.cats.CatsKernel.complexShow()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.cats.CatsKernelInstances.exactNumberShow()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.cats.CatsKernelInstances.numberShow()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.cats.CatsKernelInstances.realShow()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.cats.CatsKernelInstances.fieldShow()cats.Show"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.cats.CatsKernelInstances.complexShow()cats.Show"),
    // #733 (2): `Rational.findRepeatingSequence` constructs the repeating decimal by long division
    // instead of searching for it, and long division needs no factorisation, so the third
    // parameter -- the denominator's prime factors -- goes, and with it `MAX_PRIME_FACTORS`, which
    // only bounded that factorisation. The issue said to keep the signature; it was written before
    // it was clear the parameter would be dead.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.MAX_PRIME_FACTORS()Int"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.findRepeatingSequence(scala.math.BigInt,scala.math.BigInt,scala.collection.immutable.Seq)scala.util.Try"),
    // #766: the symbols the library writes are declared once, in `Notation`. `Representation`
    // declared four of them; they move, and its `sPiAlt*` spellings, which only `apply` accepts, stay.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Representation.sDegree()java.lang.String"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Representation.sE()java.lang.String"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Representation.sEi()java.lang.String"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Representation.sPi()java.lang.String"),
    // #772: "pi" and "PI" are spellings of pi every parser accepts, so they are in Lexicon.pi now,
    // with the Greek letter; only "Radian", the name of the unit, stays with Representation.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Representation.sPiAlt0()java.lang.String"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Representation.sPiAlt2()java.lang.String"),
    // #777: expression's ExpressionParser, which built token types that nothing read, is replaced by
    // parse's PlainParser, and the token types are deleted; so is ArithmeticParser, a copy of
    // core.parse.ExpressionParser that #396 left behind, with its three numeric objects.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ArithmeticParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ArithmeticParser$BadFactor"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ArithmeticParser$BadFactor$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ArithmeticParser$Expr"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ArithmeticParser$Expr$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ArithmeticParser$Expression"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ArithmeticParser$Factor"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ArithmeticParser$FloatingPoint"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ArithmeticParser$FloatingPoint$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ArithmeticParser$Parentheses"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ArithmeticParser$Parentheses$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ArithmeticParser$Term"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ArithmeticParser$Term$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ArithmeticParserNumeric"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.DoubleArithmeticParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.DoubleArithmeticParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.EmptyExpression"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.EmptyExpression$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.Expression"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.Expression$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParser$BadFactor"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParser$BadFactor$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParser$Expr"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParser$Expr$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParser$Factor"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParser$FloatingPoint"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParser$FloatingPoint$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParser$Parentheses"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParser$Parentheses$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParser$Term"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParser$Term$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParser$Tokens"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParserException"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionParserException$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionToken"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionToken$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionTokens"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ExpressionTokens$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.IntArithmeticParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.IntArithmeticParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ParseException"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ParseException$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.RationalArithmeticParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.RationalArithmeticParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.TokenType"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.TokenType$"),
    // #770 (4): Constants' decimal strings are named for what they hold, phiDigits and the rest,
    // because an s-name everywhere else is a symbol the library writes, and two of them collided
    // with Notation.sPhi and Notation.sGamma.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Constants.sPhi()java.lang.String"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Constants.sGamma()java.lang.String"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Constants.sG()java.lang.String"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Constants.sBoltzmann()java.lang.String"),
    // #273 (1): `Rational.renderConditional(exact)` was only ever called with `true`, so it always
    // returned `(renderLossless, true)`; it is deleted rather than retyped to `Option[String]`.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.renderConditional(Boolean)scala.Tuple2"),
    // #768 (71): the mill and its parsers moved down to algebra.grammar.mill, where they evaluate
    // through MathAlgebra, so every class in expression.mill and expression.parse has gone, along
    // with the mill's own small expression tree (TerminalExpression, MonadicExpression and
    // DyadicExpression) and the Expr item that held it.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Add"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Add$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Anadic"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Chs"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Chs$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Close"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Close$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Clr"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Clr$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Cos"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Cos$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Divide"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Divide$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Dyadic"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Dyadic$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Dyadic$DyadicOrdering$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.DyadicExpression"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.DyadicExpression$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Empty"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Empty$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Exponent"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Exponent$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Expr"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Expr$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Expression"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Expression$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Inv"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Inv$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Item"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Item$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Ln"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Ln$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Mill"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Mill$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.MillException"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.MillException$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Monadic"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.MonadicExpression"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.MonadicExpression$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Multiply"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Multiply$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Noop"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Noop$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Open"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Open$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Power"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Power$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Sin"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Sin$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Sqrt"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Sqrt$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Subtract"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Subtract$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Swap"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.Swap$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.TerminalExpression"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.mill.TerminalExpression$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseMillParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseMillParser$AnadicTerm"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseMillParser$AnadicTerm$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseMillParser$MonadicTerm"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseMillParser$MonadicTerm$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseMillParser$Term"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.MillParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.MillParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ShuntingYardParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ShuntingYardParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ShuntingYardParser$InfixToken"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ShuntingYardParser$InfixToken$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ShuntingYardParser$ShuntingYard"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ShuntingYardParser$ShuntingYard$"),
  )
)

// ============================================================================
// MODULE DEFINITIONS
// ============================================================================

// ----------------------------------------------------------------------------
// BUILD TOOLING — not a library module, not published
// Provides the Scala 3 TASTy-walking process launched by generateMermaidDiagram.
// ----------------------------------------------------------------------------
lazy val mermaid = (project in file("mermaid"))
  .settings(
    name             := "mermaid",
    scalaVersion     := scalaVersionNumber,
    publish / skip   := true,
    // Build tooling, never published, so there is no previous artifact for MiMa to compare against.
    mimaFailOnNoPrevious := false,
    Test / test      := {},
    // NOTE this version tracks scalaVersionNumber and is not free to lag behind it. tasty-query
    // reads a fixed TASTy format version, and 1.6.1 reads at most 28.7 (Scala 3.7) while this
    // build now emits 28.9. Every lookup therefore threw, MermaidMain caught each one in a Try
    // and wrote six empty diagrams over the real ones, and exited 0 while doing it -- the same
    // silent-zero failure as issue #217. See issue #645. 1.10.0 is built against Scala 3.10 and
    // crashes the 3.9 compiler (`asTerm called on not-a-Term`), so 1.9.0 is the one that matches.
    libraryDependencies += "ch.epfl.scala" %% "tasty-query" % "1.9.0",
    testScalacOptions
  )

lazy val root = (project in file("."))
  .enablePlugins(ScalaUnidocPlugin, MermaidDiagramGenerator, PackageGraph, GhpagesPlugin)
  .aggregate(core, algebra, expression, parse, dimensions, top, worksheets)
  // mermaid is NOT in aggregate: it is build tooling, not a library module
  .dependsOn(top)
  .settings(
    testScalacOptions,
    name := "number",
    scalaVersion := scalaVersionNumber,

    // Unidoc settings - create unified scaladoc for all modules
    ScalaUnidoc / unidoc / unidocProjectFilter :=
      inProjects(core, algebra, expression, parse, top),

    // Scaladoc options for the unified documentation
    ScalaUnidoc / unidoc / scalacOptions ++= Seq(
      "-groups",
      "-doc-title", "Number - Scala Mathematical Library",
      "-doc-version", version.value,
      "-sourcepath", (LocalRootProject / baseDirectory).value.getAbsolutePath,
      "-doc-root-content", (LocalRootProject / baseDirectory).value + "/rootdoc.txt"
    ),

    // ------------------------------------------------------------------------
    // PACKAGE-LEVEL ARCHITECTURE (#645)
    // ------------------------------------------------------------------------
    // The strong components of the package graph that are known and accepted. This is the same
    // device as mimaBinaryIssueFilters above: a written-down baseline that has to be edited
    // deliberately. `sbt packageGraphCheck` fails if the measured components differ from this
    // list IN EITHER DIRECTION -- a new cycle fails, and so does a cycle that has been fixed,
    // until this list and docs/diagrams/packages.mmd are updated to say so. That second half is
    // what keeps the record honest; docs/diagrams went stale precisely because nothing checked it.
    //
    // The graph is read from the compiled classes, not from import clauses: a package can name
    // nothing from another and still depend on it, through forwarders for inherited members or a
    // guard that typechecks via an implicit conversion. See project/PackageGraph.scala and
    // docs/architecture/package-dependencies.md, which carry the measured cases.
    packageGraphKnownCycles := Seq(
      // NOTE core.inner <-> core.numerical, the knot the whole sweep was about, is UNTIED as of
      // #652 and is deliberately no longer listed here. core.misc left it in #641, asNumber left
      // Rational in #653, and what held it together after that was one two-line implicit
      // conversion, Rational.convertToNumber, which has moved up to Number.rationalToNumber.
      // core.inner now depends on core.misc and core.parse only. If this Set ever has to come
      // back, something has reached back up: read docs/architecture/package-dependencies.md
      // before adding it.
      //
      // Approximate, Can, Context, TypeSafe and Valuable are meant to be the abstractions, and
      // all five name concrete eager types (Eager, Complex, Real, Nat, Structure) directly.
      Set("algebra.core", "algebra.eager"),
      // Equation and QuadraticEquation are stated in terms of Expression, and Root, BiFunction
      // and ExpressionExtractors pattern-match on them.
      Set("expression.algebraic", "expression.expr")
      // NOTE expression.mill <-> expression.parse, the parser-beside-its-type knot that #643
      // untied inside core, is UNTIED as of #768: the mill evaluates through MathAlgebra, so it
      // and its two parsers moved down into one package, algebra.grammar.mill, and both
      // expression packages are gone.
    ),

    // The unified Scaladoc is published to https://rchillyard.github.io/Number/latest/api/ by `sbt ghpagesPushSite`
    ScalaUnidoc / siteSubdirName := "latest/api",
    addMappingsToSiteDir(ScalaUnidoc / packageDoc / mappings, ScalaUnidoc / siteSubdirName),
    git.remoteRepo := "git@github.com:rchillyard/Number.git"
  )
  .settings(mimaSettings)

lazy val core = (project in file("core"))
  .settings(
    scalaVersion := scalaVersionNumber,
    testScalacOptions,

    libraryDependencies ++= Seq(
      "com.phasmidsoftware" %% "flog" % flogVersion,
      "com.phasmidsoftware" %% "matchers" % matchersVersion,
      "org.apache.commons" % "commons-math3" % apacheCommonsVersion,
      "org.scala-lang.modules" %% "scala-parser-combinators" % scalaParserCombinatorsVersion,
      // NOTE algebra is declared, not inherited. Until 1.13.0 it arrived only through spire 0.18.0, at
      // 2.8.0, while nothing imported spire itself; algebra.ring is used by core's cats package, by
      // algebra.eager and by MathAlgebra.fromField (#784).
      "org.typelevel" %% "algebra" % catsVersion,
      "org.typelevel" %% "cats-kernel" % catsVersion,
      "org.typelevel" %% "cats-core" % catsVersion,
      "org.typelevel" %% "discipline-scalatest" % "2.3.0" % "test",
      // The Java API tests in core/src/test/java. jupiter-interface is the sbt test *interface*:
      // without one, sbt compiles those tests and never runs them. See issue #218; it replaces
      // com.novocode % junit-interface % 0.11, which was the only JUnit 4 interface available,
      // is unmaintained since 2013, and was flagged here as a vulnerability.
      "org.junit.jupiter" % "junit-jupiter-api" % jupiterVersion % Test,
      "org.junit.jupiter" % "junit-jupiter-engine" % jupiterVersion % Test,
      "com.github.sbt.junit" % "jupiter-interface" % jupiterInterfaceVersion % Test,
      "org.scalacheck" %% "scalacheck" % scalaCheckVersion % "test", // This is used for testing Rational
      "org.typelevel" %% "cats-laws" % catsVersion % "test",
      "org.typelevel" %% "algebra-laws" % catsVersion % "test",
      "org.scalatest" %% "scalatest" % scalaTestVersion % "test",
      // NOTE Test, not Runtime: see the ThisBuild dependency above.
      "ch.qos.logback" % "logback-classic" % logbackClassicVersion % Test
    )
  )
  .settings(mimaSettings)

lazy val algebra = (project in file("algebra"))
  .settings(
    scalaVersion := scalaVersionNumber,
    testScalacOptions,

    // NOTE these three arrived in 1.12.0 with the first law specs this module ever had (#668).
    // Until then it had none of them: `.dependsOn(core)` is compile-scoped, so core's own test
    // dependencies never reached here, and a discipline `checkAll` could not have compiled in
    // this module even if someone had written one. That is the real reason every `checkAll` in
    // the repository was in `core`, and why a commutativity failure in `Angle` (#512) went
    // unnoticed: it was a gap in the build, not an oversight in the tests.
    libraryDependencies ++= Seq(
      "org.scalacheck" %% "scalacheck" % scalaCheckVersion % "test",
      "org.typelevel" %% "discipline-scalatest" % "2.3.0" % "test",
      "org.typelevel" %% "algebra-laws" % catsVersion % "test"
    )
  )
  .settings(mimaSettings)
  .dependsOn(core)

lazy val expression = (project in file("expression"))
  .settings(
    scalaVersion := scalaVersionNumber,
    testScalacOptions
  )
  .settings(mimaSettings)
  .dependsOn(core, algebra)

lazy val parse = (project in file("parse"))
  .settings(
    scalaVersion := scalaVersionNumber,
    testScalacOptions,

    libraryDependencies ++= Seq(
    )
  )
  .settings(mimaSettings)
  .dependsOn(core, algebra, expression, dimensions)

lazy val top = (project in file("top"))
  .settings(
    scalaVersion := scalaVersionNumber,
    testScalacOptions
  )
  .settings(mimaSettings)
  .dependsOn(core, algebra, expression, parse, dimensions)

lazy val dimensions = (project in file("dimensions"))
  .settings(
    scalaVersion := scalaVersionNumber,
    testScalacOptions
  )
  .settings(mimaSettings)
  .dependsOn(algebra, core)

// ----------------------------------------------------------------------------
// WORKSHEETS — not a library module, not published, holds no sources of its own
//
// A `.sc` file sits on no source path, so `sbt compile` never looks at one and a worksheet
// can stop compiling without anything going red. Five of them did exactly that in a package
// move and nobody noticed until they were opened by hand; that is issue #684.
//
// This module closes the loop. `generateWorksheetWrappers` finds every `.sc` in the
// repository, wraps each one in an `object`, and writes the result into this module's TEST
// source tree, where `sbt Test/compile` and `sbt test` — both of which CI runs — compile it
// against `top` and therefore against every module. A worksheet that stops compiling now
// fails the build.
//
// It is the TEST scope on purpose, and the module holds no Compile sources at all:
//
//   - `packageGraphCheck` reads `Compile / classDirectory` across the aggregates, so putting
//     the wrappers in Compile would add 34 generated objects to the package graph and change
//     the component counts that check exists to hold still;
//   - `unidoc` takes an explicit project list, which this is not in;
//   - scoverage instruments Compile sources, so coverage is unaffected.
//
// It IS aggregated, unlike `mermaid`. A module outside the aggregate is only reached by the
// commands that name it, which is the same silence this module was written to remove.
//
// This catches compilation, and nothing else. It would have caught all five of the package-move
// casualties in #684 and none of #606, which compiled perfectly and computed the wrong answer.
// For that, a worksheet needs a mirror spec; seven have one.
// ----------------------------------------------------------------------------

lazy val generateWorksheetWrappers = taskKey[Seq[File]]("Wrap every .sc worksheet in an object, so that the compiler sees it")

lazy val worksheets = (project in file("worksheets"))
  .settings(
    name := "worksheets",
    scalaVersion := scalaVersionNumber,
    publish / skip := true,
    // Generated wrappers, never published, so there is no previous artifact for MiMa.
    mimaFailOnNoPrevious := false,

    // A worksheet is a scratchpad: it discards values, leaves imports unused and ends lines on
    // an expression. Those are the three things the shared options forbid, so they come off
    // here — and ONLY here, which is the reason this is a module of its own rather than a
    // source generator bolted onto `top`, whose own tests would have lost -Werror with it.
    // Everything else stays: a type error, a missing member or a bad import still fails.
    Test / scalacOptions ~= (_.filterNot(Set("-Werror", "-Wvalue-discard", "-Wnonunit-statement", "-Wunused:all"))),

    Test / sourceGenerators += generateWorksheetWrappers.taskValue,

    generateWorksheetWrappers := {
      val log = streams.value.log
      val repo = (LocalRootProject / baseDirectory).value
      val out = (Test / sourceManaged).value / "worksheets"

      val worksheetFiles = (repo ** "*.sc").get()
        .filterNot(_.getAbsolutePath.split(java.io.File.separatorChar).contains("target"))
        .sortBy(_.getAbsolutePath)

      // NOTE the guard. A glob that matches nothing generates nothing, compiles cleanly and
      // reports success — the silent zero of issue #217, and precisely the failure this module
      // exists to prevent. If the worksheets ever move or go away, this must be edited knowingly.
      if (worksheetFiles.isEmpty)
        sys.error(s"no .sc worksheets found under $repo: see the NOTE in build.sbt (#684)")

      val wrappers = worksheetFiles.map { f =>
        // The name need only be a legal identifier and unique. `Flog template.sc` is why the
        // sanitising is here at all.
        val objectName = "Worksheet_" + f.getName.stripSuffix(".sc").map(c => if (c.isLetterOrDigit) c else '_')
        (objectName, f)
      }

      wrappers.groupBy(_._1).filter(_._2.size > 1).foreach { case (objectName, clashes) =>
        sys.error(s"two worksheets both wrap to $objectName: ${clashes.map(_._2).mkString(", ")}")
      }

      val generated = wrappers.map { case (objectName, f) =>
        val relative = repo.toPath.relativize(f.toPath).toString
        // The whole header is on the opening line, so that a compiler error points at the
        // worksheet's own line number plus exactly one. Scala has no line directive, so one is
        // the best that can be done, and a multi-line header would make it four.
        //
        // Built by concatenation rather than stripMargin: a worksheet line may begin with `|`.
        val content =
          s"object $objectName { // GENERATED from $relative by generateWorksheetWrappers in build.sbt (#684) — do not edit; lines below are the worksheet's, offset by one\n" +
            IO.read(f) +
            "\n}\n"
        val target = out / s"$objectName.scala"
        // Written only when it has changed, so that an unchanged worksheet does not force a
        // recompile of the lot on every build.
        if (!target.exists() || IO.read(target) != content) IO.write(target, content)
        target
      }

      // A worksheet that has been deleted or renamed would otherwise keep compiling from its
      // stale wrapper.
      val stale = (out ** "*.scala").get().toSet -- generated.toSet
      stale.foreach(IO.delete)

      log.info(s"worksheets: wrapped ${generated.size} .sc files for compilation")
      generated
    }
  )
  .dependsOn(top)

// ============================================================================
// GLOBAL SETTINGS
// ============================================================================

Test / parallelExecution := false


// ============================================================================
// USAGE NOTES
// ============================================================================
// The compiler options (above) are the ones that all the Phasmid libraries share.
// -Wvalue-discard and -Wnonunit-statement catch, among other things, a rogue + operator
// whose result is silently discarded.
//
// The -Wnonunit-statement option is filtered out for test code (testScalacOptions)
// because ScalaTest's assertions return Assertion, not Unit, and having multiple
// assertions in a test would trigger warnings.
// ============================================================================
