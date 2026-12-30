// build.sbt for the Number project

import com.typesafe.tools.mima.core._

ThisBuild / organization := "com.phasmidsoftware"

// NOTE a minor version after a release: under pvp 1.16.0 may break binary compatibility with 1.15.6.
// MiMa still checks against previousRelease, so each break is deliberate: a filter in `mimaSettings`
// under a heading naming its issue, and a line in HISTORY. The filters are retired after 1.16.0 ships.
ThisBuild / version := "1.16.0"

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
val previousRelease = "1.15.6"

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
  // NOTE these filters are for 1.16.0 only: retire them once it is published, as 1.15.0's 124 were (#1016),
  // 1.14.0's (#923), 1.13.0's (#798) and 1.12.0's (#686). A filter kept past the release it was written
  // for silently excuses the same break happening again. Each deliberate break adds its filters below,
  // under a heading naming its issue, copied verbatim from MiMa's own failing output.
  mimaBinaryIssueFilters ++= Seq(
    // #1026: the algebra.core <-> algebra.eager cycle. Approximate, the Can traits (with Scalable and
    // CanPower) and DyadicOps moved from algebra.core to algebra.eager; Valuable.materialize gives a
    // Valuable; Lazy.unit takes a Valuable; maybeStructure, asNumber, valuableToMaybeField and the
    // Valuable extractor moved to Eager; TypeSafe.category is overridden per category.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.Valuable.$init$(com.phasmidsoftware.number.algebra.core.Valuable)Unit"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.Valuable.asNumber()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.Valuable.maybeStructure()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.Valuable.unapply(com.phasmidsoftware.number.algebra.core.Valuable)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.Valuable.valuableToMaybeField(com.phasmidsoftware.number.algebra.core.Valuable)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.AbstractRoot.asNumber()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.AbstractRoot.maybeStructure()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.AbstractTranscendental.asNumber()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.AbstractTranscendental.maybeStructure()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Aggregate.asNumber()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Aggregate.maybeStructure()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.BinaryFunction.asNumber()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.BinaryFunction.maybeStructure()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Euler.asNumber()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Euler.maybeStructure()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Expression.unit(com.phasmidsoftware.number.algebra.eager.Eager)com.phasmidsoftware.number.algebra.core.Lazy"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.External.asNumber()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.External.maybeStructure()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Noop.asNumber()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.Noop.maybeStructure()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.UniFunction.asNumber()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.UniFunction.maybeStructure()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.ValueExpression.asNumber()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.ValueExpression.maybeStructure()scala.Option"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.core.Lazy.unit(com.phasmidsoftware.number.algebra.eager.Eager)com.phasmidsoftware.number.algebra.core.Lazy"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.expression.expr.AbstractRoot.unit(com.phasmidsoftware.number.algebra.eager.Eager)com.phasmidsoftware.number.algebra.core.Lazy"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.expression.expr.AbstractTranscendental.unit(com.phasmidsoftware.number.algebra.eager.Eager)com.phasmidsoftware.number.algebra.core.Lazy"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.expression.expr.Aggregate.unit(com.phasmidsoftware.number.algebra.eager.Eager)com.phasmidsoftware.number.algebra.core.Lazy"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.expression.expr.BinaryFunction.unit(com.phasmidsoftware.number.algebra.eager.Eager)com.phasmidsoftware.number.algebra.core.Lazy"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.expression.expr.Euler.unit(com.phasmidsoftware.number.algebra.eager.Eager)com.phasmidsoftware.number.algebra.core.Lazy"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.expression.expr.External.unit(com.phasmidsoftware.number.algebra.eager.Eager)com.phasmidsoftware.number.algebra.core.Lazy"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.expression.expr.Noop.unit(com.phasmidsoftware.number.algebra.eager.Eager)com.phasmidsoftware.number.algebra.core.Lazy"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.expression.expr.UniFunction.unit(com.phasmidsoftware.number.algebra.eager.Eager)com.phasmidsoftware.number.algebra.core.Lazy"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.expression.expr.ValueExpression.unit(com.phasmidsoftware.number.algebra.eager.Eager)com.phasmidsoftware.number.algebra.core.Lazy"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.core.Valuable.materialize()com.phasmidsoftware.number.algebra.eager.Eager"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.Angle.*(Int)com.phasmidsoftware.number.algebra.core.Scalable"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.InversePower.*(Int)com.phasmidsoftware.number.algebra.core.Scalable"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.LinearSolution.*(Int)com.phasmidsoftware.number.algebra.core.Scalable"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.QuadraticSolution.*(Int)com.phasmidsoftware.number.algebra.core.Scalable"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.RationalNumber.*(Int)com.phasmidsoftware.number.algebra.core.Scalable"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.Real.*(Int)com.phasmidsoftware.number.algebra.core.Scalable"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.WholeNumber.*(Int)com.phasmidsoftware.number.algebra.core.Scalable"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.expression.algebraic.LinearEquation.*(Int)com.phasmidsoftware.number.algebra.core.Scalable"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.expression.algebraic.QuadraticEquation.*(Int)com.phasmidsoftware.number.algebra.core.Scalable"),
    ProblemFilters.exclude[InheritedNewAbstractMethodProblem]("com.phasmidsoftware.number.expression.algebraic.Equation.*(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.algebra.eager.Scalable"),
    ProblemFilters.exclude[InheritedNewAbstractMethodProblem]("com.phasmidsoftware.number.expression.expr.AtomicExpression.approximation(Boolean)scala.Option"),
    ProblemFilters.exclude[InheritedNewAbstractMethodProblem]("com.phasmidsoftware.number.expression.expr.CompositeExpression.approximation(Boolean)scala.Option"),
    ProblemFilters.exclude[InheritedNewAbstractMethodProblem]("com.phasmidsoftware.number.expression.expr.Expression.approximation(Boolean)scala.Option"),
    ProblemFilters.exclude[InheritedNewAbstractMethodProblem]("com.phasmidsoftware.number.expression.expr.Multiple.approximation(Boolean)scala.Option"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.core.Approximate"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.core.Can"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.core.CanAdd"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.core.CanAddAndSubtract"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.core.CanMultiply"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.core.CanMultiplyAndDivide"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.core.CanNegate"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.core.CanPower"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.core.DyadicOps"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.core.Scalable"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Algebraic"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Angle"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.BinaryExponential"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Complex"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Eager"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.ExactNumber"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Exponential"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Functional"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.InversePower"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.LinearSolution"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Nat"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.NatZero$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.NaturalExponential"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Number"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.QuadraticSolution"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Radians"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.RationalNumber"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.RationalValued"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Real"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Real$Infinity$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Scalar"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Solution"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Succ"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Transformed"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.WholeNumber"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.algebraic.Equation"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.algebraic.LinearEquation"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.algebraic.QuadraticEquation"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.AbstractRoot"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.AbstractTranscendental"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.Aggregate"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.AtomicExpression"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.BiFunction"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.BinaryFunction"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.CompositeExpression"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.E$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.Euler"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.EulerMascheroni$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.Expression"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.External"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.Half$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.I$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.Infinity$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.L2$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.LgE$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.LinearRoot"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.Literal"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.MinusOne$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.Multiple"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.NamedConstant"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.Noop"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.One$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.Pi$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.QuadraticRoot"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.Root"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.ScalarConstant"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.Transcendental"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.Two$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.UniFunction"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.ValueExpression"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.expr.Zero$"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.Lazy.unit(com.phasmidsoftware.number.algebra.core.Valuable)com.phasmidsoftware.number.algebra.core.Lazy"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.Valuable.materialize()com.phasmidsoftware.number.algebra.core.Valuable"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Eager.com$phasmidsoftware$number$algebra$eager$Eager$$super$product(com.phasmidsoftware.number.algebra.core.Valuable)com.phasmidsoftware.number.algebra.core.Valuable"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Eager.com$phasmidsoftware$number$algebra$eager$Eager$$super$sum(com.phasmidsoftware.number.algebra.core.Valuable)com.phasmidsoftware.number.algebra.core.Valuable"),
    // #1027: the expression.algebraic <-> expression.expr cycle. An Equation is a Branched[Solution]: its
    // branch is the solution itself, not a Literal of it.
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.expression.algebraic.LinearEquation.branched(Int)com.phasmidsoftware.number.expression.expr.Expression"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.expression.algebraic.QuadraticEquation.branched(Int)com.phasmidsoftware.number.expression.expr.Expression"),
    // #1089: algebra's Complex is a trait. The case class that wrapped core's Complex is FuzzyComplex, and an exact
    // complex value made from algebra's types is an ExactComplex. MiMa reports the class-to-trait change once, and
    // no longer checks the members of the class it replaces.
    ProblemFilters.exclude[IncompatibleTemplateDefProblem]("com.phasmidsoftware.number.algebra.eager.Complex"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Complex.apply(com.phasmidsoftware.number.core.numerical.Complex,scala.Option)com.phasmidsoftware.number.algebra.eager.Complex"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.Complex.unapply(com.phasmidsoftware.number.algebra.eager.Complex)com.phasmidsoftware.number.algebra.eager.Complex"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Complex.<init>$default$2(com.phasmidsoftware.number.core.numerical.Complex)scala.Option"),
    // #1018: QuadraticSolution.base is a Scalar, in the constructor, copy, apply and Algebraic.apply.
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.Algebraic.apply(com.phasmidsoftware.number.algebra.eager.Structure,com.phasmidsoftware.number.algebra.eager.Structure,Int)com.phasmidsoftware.number.algebra.eager.Algebraic"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.QuadraticSolution.<init>$default$5(com.phasmidsoftware.number.algebra.eager.Structure,com.phasmidsoftware.number.algebra.eager.Structure,Int,Boolean)scala.Option"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.QuadraticSolution.apply(com.phasmidsoftware.number.algebra.eager.Structure,com.phasmidsoftware.number.algebra.eager.Structure,Int,Boolean)com.phasmidsoftware.number.algebra.eager.QuadraticSolution"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.QuadraticSolution.apply(com.phasmidsoftware.number.algebra.eager.Structure,com.phasmidsoftware.number.algebra.eager.Structure,Int,Boolean,scala.Option)com.phasmidsoftware.number.algebra.eager.QuadraticSolution"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.QuadraticSolution.copy(com.phasmidsoftware.number.algebra.eager.Structure,com.phasmidsoftware.number.algebra.eager.Structure,Int,Boolean,scala.Option)com.phasmidsoftware.number.algebra.eager.QuadraticSolution"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.algebra.eager.QuadraticSolution.this(com.phasmidsoftware.number.algebra.eager.Structure,com.phasmidsoftware.number.algebra.eager.Structure,Int,Boolean,scala.Option)Unit"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.QuadraticSolution._1()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.QuadraticSolution.copy$default$1()com.phasmidsoftware.number.algebra.eager.Structure"),
    // #1018: Scalar is Negatable[Scalar], so negate gives a Scalar, where it gave a Structure.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Scalar.negate()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.Angle.negate()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.RationalNumber.negate()com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.algebra.eager.WholeNumber.negate()com.phasmidsoftware.number.algebra.eager.Structure"),
    // #1088: AbsoluteFuzz and RelativeFuzz hold the fuzz as stated, a third field with a default; the extractors
    // still match two fields, and equality and hashing ignore it.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.AbsoluteFuzz.apply(java.lang.Object,com.phasmidsoftware.number.core.inner.Shape,com.phasmidsoftware.number.core.inner.HasValue)com.phasmidsoftware.number.core.inner.AbsoluteFuzz"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.AbsoluteFuzz.copy(java.lang.Object,com.phasmidsoftware.number.core.inner.Shape,com.phasmidsoftware.number.core.inner.HasValue)com.phasmidsoftware.number.core.inner.AbsoluteFuzz"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.AbsoluteFuzz.this(java.lang.Object,com.phasmidsoftware.number.core.inner.Shape,com.phasmidsoftware.number.core.inner.HasValue)Unit"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.RelativeFuzz.apply(Double,com.phasmidsoftware.number.core.inner.Shape,com.phasmidsoftware.number.core.inner.HasValue)com.phasmidsoftware.number.core.inner.RelativeFuzz"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.RelativeFuzz.copy(Double,com.phasmidsoftware.number.core.inner.Shape,com.phasmidsoftware.number.core.inner.HasValue)com.phasmidsoftware.number.core.inner.RelativeFuzz"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.RelativeFuzz.this(Double,com.phasmidsoftware.number.core.inner.Shape,com.phasmidsoftware.number.core.inner.HasValue)Unit"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.inner.AbsoluteFuzz.unapply(com.phasmidsoftware.number.core.inner.AbsoluteFuzz)com.phasmidsoftware.number.core.inner.AbsoluteFuzz"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.inner.RelativeFuzz.unapply(com.phasmidsoftware.number.core.inner.RelativeFuzz)com.phasmidsoftware.number.core.inner.RelativeFuzz"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Fuzziness.stated()scala.Option")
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
      // NOTE algebra.core <-> algebra.eager is UNTIED as of #1026 (1.16.0): Approximate, the Can traits
      // and DyadicOps, which are stated in terms of the eager types, moved down into algebra.eager;
      // Valuable.materialize gives a Valuable, which Eager and Expression narrow; and the method bodies
      // that matched on eager types (category, the Field conversion, render(width)) moved to those types.
      //
      // NOTE expression.algebraic <-> expression.expr is UNTIED as of #1027 (1.16.0): an Equation's
      // branch is its Solution, not a Literal of it, and the equations throw AlgebraException. So the
      // list is empty: there is no package cycle in Number. A new one fails the build.
      //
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
  .dependsOn(core, algebra, dimensions)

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
// Compilation alone would have caught all five of the package-move casualties in #684 and none
// of #606, which compiled perfectly and computed the wrong answer. For that, the module also
// holds WorksheetTranscripts (#972), in its test tree: `worksheetTranscriptCheck` runs every
// worksheet through the REPL and compares what it prints with docs/worksheets, and
// `generateWorksheetTranscripts` rewrites them. See worksheets/README.md.
// ----------------------------------------------------------------------------

lazy val generateWorksheetWrappers = taskKey[Seq[File]]("Wrap every .sc worksheet in an object, so that the compiler sees it")
lazy val generateWorksheetTranscripts = taskKey[Unit]("Run every worksheet through the REPL and write what it prints to docs/worksheets (#972)")
lazy val worksheetTranscriptCheck = taskKey[Unit]("Fail if any worksheet prints something other than its committed transcript (#972)")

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
    // The REPL that WorksheetTranscripts drives (#972).
    libraryDependencies += "org.scala-lang" %% "scala3-repl" % scalaVersionNumber % Test,

    // The transcripts are made in a forked JVM, so that the REPL's classpath is exactly this
    // module's test classpath, and run from the repository root, where they are committed.
    Test / run / fork := true,
    Test / run / baseDirectory := (LocalRootProject / baseDirectory).value,
    generateWorksheetTranscripts := (Test / runMain).toTask(" com.phasmidsoftware.number.worksheets.WorksheetTranscripts write").value,
    worksheetTranscriptCheck := (Test / runMain).toTask(" com.phasmidsoftware.number.worksheets.WorksheetTranscripts check").value,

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
