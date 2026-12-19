// build.sbt for the Number project

import com.typesafe.tools.mima.core._

ThisBuild / organization := "com.phasmidsoftware"

// NOTE 1.14.0 is a breaking release (#865): under pvp a minor version may break binary
// compatibility with previousRelease, and each deliberate break carries a filter in `mimaSettings`.
ThisBuild / version := "1.14.0"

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
val previousRelease = "1.13.5"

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
  // NOTE the events can lose results, so the counts above are not the last word. sbt's serial
  // runner keeps only one result per suite name, and a framework that splits a suite into nested
  // tasks under that one name -- ScalaCheck's `Properties` does -- loses all but the suite's own
  // empty result: passes and failures alike (#843). `overall` is computed before that loss, so it
  // still fails the build when a dropped result was a failure.
  val failed = outputs.filter(_.overall != TestResult.Passed)
  if (failed.nonEmpty) sys.error(s"${failed.size} module(s) did not pass, though the counts above show no failure")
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
  // NOTE the 1.14.0 breaks against 1.13.5, copied verbatim from MiMa's own failing output (#865).
  // Retire them all once 1.14.0 is published and previousRelease moves to it, as 1.13.0's 353 were
  // (#798) and 1.12.0's (#686): a filter kept past the release it was written for silently excuses
  // the same break happening again, and when they go, so does the mima.core import at the top of
  // this file. Number keeps its filters here rather than in src/main/mima-filters/.
  mimaBinaryIssueFilters ++= Seq(
    // #838: number.problems (PotHoles), and top's SetGame and Natural (with Roman and RomanParser), are removed.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.problems.PotHoles"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.problems.PotHoles$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Attribute"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Card"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Card$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Color"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Color$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Natural"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Natural$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Number"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Number$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Roman"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Roman$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.RomanParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Set"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Set$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.SetGame"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.SetGame$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.SetGame$package"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.SetGame$package$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Shading"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Shading$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Shape"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Shape$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Successor"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Successor$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Zero"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.Zero$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.top.main"),
    // 16a87b34: core.misc's Lab, Lab2, Pi (and PiMain), RNG (BaseRNG, RandomLong) and XXX, which are not library code, are removed.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.BaseRNG"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Lab"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Lab$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Lab2"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Lab2$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Pi"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Pi$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.PiMain"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.PiMain$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.RNG"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.RandomLong"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.RandomLong$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.XXX"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.XXX$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.XXX$Cicada"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.XXX$Cicada$"),
    // #567: algebra Real.power, deprecated in 1.13.5, is removed.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Real.power(com.phasmidsoftware.number.core.inner.Rational)scala.Option"),
    // #866: Fuzziness.MinimumStatableAbsoluteFuzz, deprecated in 1.13.5, is removed.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Fuzziness.MinimumStatableAbsoluteFuzz()Double"),
    // #852: ExpressionBiFunction loses its unused isExact parameter and val.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.ExpressionBiFunction.isExact()Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.ExpressionBiFunction.this(java.lang.String,scala.Function2,Boolean,scala.Option,scala.Option)Unit"),
    // #563: Real.normalize widens from Real to Number.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Real.normalize()com.phasmidsoftware.number.algebra.eager.Real"),
    // #330: the class ExactNumber is gone; the object builds and matches a FuzzyNumber with no fuzz.
    // Every member of the class and of the companion's old signatures is affected, hence the wildcard.
    ProblemFilters.exclude[Problem]("com.phasmidsoftware.number.core.numerical.ExactNumber*"),
    ProblemFilters.exclude[Problem]("com.phasmidsoftware.number.cats.CatsKernelInstances.exactNumberEq"),
    ProblemFilters.exclude[Problem]("com.phasmidsoftware.number.cats.CatsKernelInstances.exactNumberOrder"),
    ProblemFilters.exclude[Problem]("com.phasmidsoftware.number.cats.CatsKernel.exactNumberEq"),
    ProblemFilters.exclude[Problem]("com.phasmidsoftware.number.cats.CatsKernel.exactNumberOrder"),
    // #251: the abstract class GeneralNumber is merged into FuzzyNumber, its only subclass; the object
    // GeneralNumber remains, so only the class's members and FuzzyNumber's parentage are affected.
    ProblemFilters.exclude[Problem]("com.phasmidsoftware.number.core.numerical.GeneralNumber.*"),
    ProblemFilters.exclude[Problem]("com.phasmidsoftware.number.core.numerical.GeneralNumber"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.times"),
    // #823: the trait Number and its companion are merged into FuzzyNumber; Number is now a deprecated type
    // alias, so every signature that named the trait erases to the class instead.
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.Scalar.apply(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.grammar.mill.Operand.apply(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.algebra.grammar.mill.Operand"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.grammar.mill.Operand.copy(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.algebra.grammar.mill.Operand"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.grammar.mill.Operand.this(com.phasmidsoftware.number.core.numerical.Number)Unit"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.applications.Approximation.converged(scala.Function1,scala.Function1,Double,com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number)scala.util.Try"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.applications.Approximation.evaluate(scala.Function1,scala.Function1,com.phasmidsoftware.number.core.numerical.Number)scala.util.Try"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.applications.Approximation.evaluateWithoutDerivative(scala.Function1,com.phasmidsoftware.number.core.numerical.Number)scala.util.Try"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.applications.Approximation.solve(Double,scala.collection.immutable.Seq,com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number)scala.util.Try"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.make(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.BaseComplex"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.power(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Complex"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.this(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number)Unit"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.Complex.apply(com.phasmidsoftware.number.core.numerical.Field,com.phasmidsoftware.number.core.numerical.Number,scala.Function2,scala.Function0)com.phasmidsoftware.number.core.numerical.BaseComplex"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.Complex.apply(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.BaseComplex"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.Complex.apply(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Field,scala.Function2,scala.Function0)com.phasmidsoftware.number.core.numerical.BaseComplex"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.Complex.numberProduct(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Complex"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian.apply(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.ComplexCartesian"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian.apply(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.ComplexCartesian"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian.copy(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.ComplexCartesian"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian.fromImaginary(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Complex"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian.make(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.BaseComplex"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian.numberProduct(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Complex"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian.this(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number)Unit"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.apply(Int,com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.ComplexPolar"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.apply(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.ComplexPolar"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.apply(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.ComplexPolar"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.apply(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number,Int)com.phasmidsoftware.number.core.numerical.ComplexPolar"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.copy(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number,Int)com.phasmidsoftware.number.core.numerical.ComplexPolar"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.make(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.BaseComplex"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.numberProduct(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Complex"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.rotate(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.ComplexPolar"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.this(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number,Int)Unit"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.±(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Field"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.Field.power(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Field"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber#NumberIsFuzzy.same(Double,com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number)Boolean"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.addFuzz(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.inner.Fuzziness)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.compare(com.phasmidsoftware.number.core.numerical.Number)Int"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.composeDyadicFuzzy(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.inner.Representation,com.phasmidsoftware.number.core.inner.DyadicOperation,Boolean,scala.Option)scala.Option"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.doAdd(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.doMultiply(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.doPower(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.fuzzyCompare(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number,Double)Int"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.plus(com.phasmidsoftware.number.core.numerical.FuzzyNumber,com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.powerWithDoubleExponent(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Number)scala.Option"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.RealField.apply(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.RealField"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.RealField.copy(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.RealField"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.RealField.power(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Field"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.RealField.this(com.phasmidsoftware.number.core.numerical.Number)Unit"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.SeriesFunction.apply(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.TaylorSeries.apply(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.Series"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.TaylorSeries.apply(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.SeriesFunction,scala.Function1,com.phasmidsoftware.number.core.numerical.Convergence)com.phasmidsoftware.number.core.numerical.TaylorSeries"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.TaylorSeries.copy(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.SeriesFunction,scala.Function1,com.phasmidsoftware.number.core.numerical.Convergence)com.phasmidsoftware.number.core.numerical.TaylorSeries"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.TaylorSeries.createSine(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.core.numerical.TaylorSeries"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.TaylorSeries.this(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.SeriesFunction,scala.Function1,com.phasmidsoftware.number.core.numerical.Convergence)Unit"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.expression.expr.Expression.convertNumber(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.expression.expr.Expression"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.expression.expr.Literal.apply(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.expression.expr.Expression"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.java.NumberJ.numberToBigDecimal(com.phasmidsoftware.number.core.numerical.Number)java.math.BigDecimal"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.java.NumberJ.numberToBigInteger(com.phasmidsoftware.number.core.numerical.Number)java.math.BigInteger"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.java.NumberJ.numberToDouble(com.phasmidsoftware.number.core.numerical.Number)java.lang.Double"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.java.NumberJ.numberToLong(com.phasmidsoftware.number.core.numerical.Number)java.lang.Long"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.Complex.argument()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.Complex.modulus()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.grammar.mill.Operand._1()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.grammar.mill.Operand.copy$default$1()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.grammar.mill.Operand.x()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.applications.Approximation.solve$default$4(Double,scala.collection.immutable.Seq)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.imag()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.modulusSquared()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.real()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Complex.argument()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Complex.modulus()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian._1()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian._2()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian.argument()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian.copy$default$1()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian.copy$default$2()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian.modulus()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian.modulusSquared()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian.x()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian.y()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar._1()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar._2()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.argument()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.copy$default$1()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.copy$default$2()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.modulus()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.modulusSquared()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.r()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar.theta()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.Field.convertToNumber(com.phasmidsoftware.number.core.numerical.Field)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.apply()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.make(Double,com.phasmidsoftware.number.core.inner.Representation,scala.Option)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.make(scala.Option)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.make(scala.util.Either,com.phasmidsoftware.number.core.inner.Representation)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.normalizeFuzz()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.simplify()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.RealField._1()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.RealField.copy$default$1()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.RealField.x()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.TaylorSeries._1()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.TaylorSeries.copy$default$1()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.TaylorSeries.point()com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.java.NumberJ.bigDecimalToNumber(java.math.BigDecimal)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.java.NumberJ.bigIntegerToNumber(java.math.BigInteger)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.java.NumberJ.doubleToNumber(java.lang.Double)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.java.NumberJ.longToNumber(java.lang.Long)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.java.NumberJ.stringToNumber(java.lang.String)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Number$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Number$NumberIsFractional"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Number$NumberIsFractional$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Number$NumberIsNumeric"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Number$NumberIsOrdering"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Number$NumberIsOrdering$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Number$NumberOps"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.make(com.phasmidsoftware.number.core.numerical.FuzzyNumber,com.phasmidsoftware.number.core.numerical.FuzzyNumber)com.phasmidsoftware.number.core.numerical.BaseComplex"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.modulusSquared()com.phasmidsoftware.number.core.numerical.FuzzyNumber"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Complex.argument()com.phasmidsoftware.number.core.numerical.FuzzyNumber"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Complex.modulus()com.phasmidsoftware.number.core.numerical.FuzzyNumber"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Complex.numberProduct(com.phasmidsoftware.number.core.numerical.FuzzyNumber)com.phasmidsoftware.number.core.numerical.Complex"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Field.power(com.phasmidsoftware.number.core.numerical.FuzzyNumber)com.phasmidsoftware.number.core.numerical.Field"),
    // #896: every MonadicOperation states its relativeCurvature, and MonadicOperationFunc takes an optional second derivative.
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.core.inner.MonadicOperation.relativeCurvature"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.MonadicOperationFunc.this"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.MonadicOperationFunc.copy"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.MonadicOperationFunc.apply"),
    // #868: SignificantSpaceParsers loses its unused implicit enabled flag and debug method, and the two parser objects their static forwarders.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.parse.SignificantSpaceParsers.enabled"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.parse.SignificantSpaceParsers.debug"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.grammar.mill.MillParser.enabled"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.grammar.mill.ShuntingYardParser.enabled"),
    // #868: Flog is a test dependency, so algebra's unused Loggable[Valuable] instance is removed.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.core.Valuable$LoggableValuable$"),
    // #535, #565: Angle.doPlus and Real.doPlus, used only by tests, are removed.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Angle.doPlus"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Real.doPlus"),
    // #502: the DyadicOperator givens for QuadraticSolution and LinearSolution, which nothing summoned, are removed.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.QuadraticSolution.given_DyadicOperator_QuadraticSolution"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.LinearSolution.given_DyadicOperator_LinearSolution"),
    // #514: CanNormalize, which only Angle extended, is removed.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.core.CanNormalize"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Angle"),
    // #473: MatchersExtras is removed; ExpressionMatchers uses Matchers' own matchOptionFunc.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.matchers.MatchersExtras"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.ExpressionMatchers"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.ExpressionMatchers.matchOptionFunc2"),
    // #440, #434: ExpressionBiFunction's unused extractor is removed, and isIdentity becomes its instance method.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.expr.ExpressionBiFunction$"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Expression.isIdentityFunction"),
    // #237: doCompare, used only by tests, is removed; use NumberIsOrdering.compare or RealFieldIsOrdering.compare.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.RealField.doCompare"),
    // #276: Rational.hasCorrectRatio moves into the tests.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.hasCorrectRatio"),
    // #298: FP.power becomes a local def of Polynomial.apply.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.FP.power"),
    // #289: Bumperator moves to expression.expr, beside Aggregate, its only user.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Bumperator"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Bumperator$"),
    // #292: the continued fractions that only the specs used move into the tests.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.ConFrac.lRoot19"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.ConFrac.lRoot3"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.ConFrac.lRoot2"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.ConFrac.root19"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.ConFrac.root2"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.ConFrac.root3"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.ConFrac.phi"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.ConFrac.E"),
    // #362: invert is declared by Field, not Numerical.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Numerical.invert"),
    // #401: Equation.shiftOrigin is renamed translate.
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.expression.algebraic.Equation.translate"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.algebraic.Equation.shiftOrigin"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.algebraic.LinearEquation.shiftOrigin"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.algebraic.QuadraticEquation.shiftOrigin"),
    // #555: Z.toInt: Int becomes Z.toBigInt: BigInt.
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.Z.toBigInt"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.Z.toInt"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Succ.toInt"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.WholeNumber.toInt"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.NatZero.toInt"),
    // #326: FuzzyDouble moves into core's tests.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.FuzzyDouble"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.FuzzyDouble$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.FuzzyDouble$FuzzyDoubleIsNumeric"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.FuzzyDouble$FuzzyDoubleIsNumeric$"),
    // #509: CanAdd.+ takes a T and no Convertible.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.CanAdd.+(com.phasmidsoftware.number.algebra.eager.Structure,algebra.ring.AdditiveCommutativeMonoid,com.phasmidsoftware.number.algebra.core.Convertible)com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Angle.+(com.phasmidsoftware.number.algebra.eager.Structure,algebra.ring.AdditiveCommutativeMonoid,com.phasmidsoftware.number.algebra.core.Convertible)com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Exponential.+(com.phasmidsoftware.number.algebra.eager.Structure,algebra.ring.AdditiveCommutativeMonoid,com.phasmidsoftware.number.algebra.core.Convertible)com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.RationalNumber.+(com.phasmidsoftware.number.algebra.eager.Structure,algebra.ring.AdditiveCommutativeMonoid,com.phasmidsoftware.number.algebra.core.Convertible)com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Real.+(com.phasmidsoftware.number.algebra.eager.Structure,algebra.ring.AdditiveCommutativeMonoid,com.phasmidsoftware.number.algebra.core.Convertible)com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.WholeNumber.+(com.phasmidsoftware.number.algebra.eager.Structure,algebra.ring.AdditiveCommutativeMonoid,com.phasmidsoftware.number.algebra.core.Convertible)com.phasmidsoftware.number.algebra.eager.Structure"),
    // #526: offset, coefficient and maybeRep leave Algebraic.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Algebraic.coefficient()Int"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Algebraic.maybeRep(com.phasmidsoftware.number.algebra.core.Context)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Algebraic.offset()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.LinearSolution.coefficient()Int"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.LinearSolution.offset()com.phasmidsoftware.number.algebra.eager.Structure"),
    // #517/#520: Lazy.add and Valuable.sum; Aggregate.add/addAll become append/appendAll.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Aggregate.addAll(scala.collection.immutable.Seq)com.phasmidsoftware.number.expression.expr.Aggregate"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.expression.expr.Aggregate.add(com.phasmidsoftware.number.expression.expr.Expression)com.phasmidsoftware.number.expression.expr.Aggregate"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.Lazy.add(com.phasmidsoftware.number.algebra.core.Lazy)com.phasmidsoftware.number.algebra.core.Lazy"),
    // #519: asMonotone becomes maybeStructure.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.Valuable.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Angle.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Complex.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Exponential.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.InversePower.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.LinearSolution.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.NatZero.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.NoScalar.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.QuadraticSolution.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.RationalNumber.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Real.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Succ.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.WholeNumber.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.AbstractRoot.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.AbstractTranscendental.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Aggregate.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.BinaryFunction.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Euler.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Noop.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.UniFunction.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.ValueExpression.asMonotone()com.phasmidsoftware.number.algebra.eager.Structure"),
    // #504/#570: compareExact is declared by Structure; Scalar.apply and createScalar move to Structure.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Scalar.apply(com.phasmidsoftware.number.core.numerical.Number)com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Scalar.createScalar(scala.util.Either,com.phasmidsoftware.number.core.inner.Representation,scala.Option)com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.Angle.compareExact(com.phasmidsoftware.number.algebra.eager.Scalar)scala.Option"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.BinaryExponential.compareExact(com.phasmidsoftware.number.algebra.eager.Exponential)scala.Option"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.Exponential.compareExact(com.phasmidsoftware.number.algebra.eager.Exponential)scala.Option"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.NaturalExponential.compareExact(com.phasmidsoftware.number.algebra.eager.Exponential)scala.Option"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.NoScalar.compareExact(com.phasmidsoftware.number.algebra.eager.Scalar)scala.Option"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.RationalNumber.compareExact(com.phasmidsoftware.number.algebra.eager.Scalar)scala.Option"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.Real.compareExact(com.phasmidsoftware.number.algebra.eager.Scalar)scala.Option"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.Scalar.compareExact(com.phasmidsoftware.number.algebra.eager.Scalar)scala.Option"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.WholeNumber.compareExact(com.phasmidsoftware.number.algebra.eager.Scalar)scala.Option"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Structure.compareExact(com.phasmidsoftware.number.algebra.eager.Structure)scala.Option"),
    // #397: two matcher functions move onto the function types.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.ExpressionMatchers.complementaryExpressions(com.phasmidsoftware.number.expression.expr.ExpressionBiFunction,com.phasmidsoftware.number.expression.expr.Expression,com.phasmidsoftware.number.expression.expr.Expression)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.ExpressionMatchers.complementaryMonadic(com.phasmidsoftware.number.expression.expr.ExpressionMonoFunction,com.phasmidsoftware.number.expression.expr.ExpressionMonoFunction)Boolean"),
    // #541: Eager.eagerToField(e) becomes the instance method e.toField.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Eager.eagerToField(com.phasmidsoftware.number.algebra.eager.Eager)com.phasmidsoftware.number.core.numerical.Field"),
    // #503: InversePower.squareRoot(x) and cubeRoot(x) become the instance methods x.squareRoot and x.cubeRoot on Number.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.InversePower.cubeRoot(Int)com.phasmidsoftware.number.algebra.eager.InversePower"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.InversePower.cubeRoot(com.phasmidsoftware.number.algebra.eager.Number)com.phasmidsoftware.number.algebra.eager.InversePower"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.InversePower.squareRoot(Int)com.phasmidsoftware.number.algebra.eager.InversePower"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.InversePower.squareRoot(com.phasmidsoftware.number.algebra.eager.Number)com.phasmidsoftware.number.algebra.eager.InversePower"),
    // #469: maybeName moves to the second parameter list of ValueExpression and Literal.
ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Literal.<init>$default$2()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Literal._2()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Literal.copy$default$2()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Literal.fromProduct(scala.Product)com.phasmidsoftware.number.expression.expr.Literal"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.ValueExpression.<init>$default$2()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.ValueExpression.ordinal(com.phasmidsoftware.number.expression.expr.ValueExpression)Int"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.Literal$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.ValueExpression$")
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
      // NOTE Test (#868): no library code uses Flog, so it is not published to users.
      "com.phasmidsoftware" %% "flog" % flogVersion % Test,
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
    // Flog template.sc uses Flog, which core takes only for its tests (#868).
    libraryDependencies += "com.phasmidsoftware" %% "flog" % flogVersion % Test,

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

// NOTE ThisBuild, so that it reaches every module: a bare Test / parallelExecution applied to the root
// project alone, which has no tests, and every module ran its suites concurrently (#623).
ThisBuild / Test / parallelExecution := false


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
