// build.sbt for the Number project

// MimaPlugin auto-imports ProblemFilters but not the problem types it is parameterised on.
import com.typesafe.tools.mima.core._

ThisBuild / organization := "com.phasmidsoftware"

ThisBuild / version := "1.12.1"

val scalaVersionNumber = "3.9.0" // the current LTS
val catsVersion = "2.13.0"
val scalaTestVersion = "3.2.19"
val scalaParserCombinatorsVersion = "2.4.0"
val nScalaTimeVersion = "2.32.0"
val apacheCommonsVersion = "3.6.1"
val matchersVersion = "1.1.0"
val flogVersion = "1.1.0"
val logbackClassicVersion = "1.5.32"
val configVersion = "1.4.6"
val jupiterVersion = "6.0.3"
// Must match the sbt-jupiter-interface plugin in project/plugins.sbt.
val jupiterInterfaceVersion = "0.19.0"

// The last version published to Maven Central, which MiMa checks each publishable module against.
// Move it on after each release.
val previousRelease = "1.11.0"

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
// a minor release may break with a release note and a filter below.
//
// NOTE `moduleName.value`, never `name.value`. moduleName is the Maven artifactId; name is the
// display name, and the two differ wherever a project's name is capitalised. They are identical
// here (each module's build.sbt sets a lowercase, hyphenated name), but the rule is the same
// across all the Phasmid libraries, so the snippet stays correct if a name is ever capitalised.
lazy val mimaSettings = Seq(
  mimaPreviousArtifacts := Set(organization.value %% moduleName.value % previousRelease),
  // DELIBERATE BREAKS in 1.12.0, described in docs/HISTORY.md. Retire the whole list when
  // previousRelease moves to 1.12.0 or later.
  //
  // Every line below was copied from MiMa's own failing output. Do not hand-write them: a filter
  // that does not match is silent, so a wrong one looks like it worked until the break resurfaces.
  mimaBinaryIssueFilters ++= Seq(
    // #636: five relocations that remove upward edges from core.inner to core.numerical, which is
    // step 1 of #631. Divides has no imports at all; Prime imports only core.misc.FP and Divides
    // and never mentions Rational, Number, Field or Real; BigNumber is the build's one Java file
    // and its only Scala user is Rational. All three move down to core.inner, taking the Goldbach,
    // MillerRabin, Primes, PrimePower, PrimeException and RandomState declarations in those files
    // with them.
    //
    // #638: core.misc.RandomState, a monadic random-state trait that nothing referred to in main
    // or test. Unrelated to the core.numerical.RandomState above beyond the name.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.RandomState"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.RandomState$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.RandomState_Java"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.RandomState_Java$"),

    // The WithFuzziness companion goes because its contents -- Asterisk, Ellipsis, the bracket
    // forms and the repeat brackets -- are notation rather than fuzziness, and are now
    // core.inner.Notation. The SquareRoot#IntToImaginary entries are the implicit class that
    // yielded a Number from inside the representation layer; it is now `i` on Number.NumberOps.
   ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.SquareRoot.IntToImaginary(Int)com.phasmidsoftware.number.core.inner.SquareRoot#IntToImaginary"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.inner.SquareRoot$IntToImaginary"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.BigNumber"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.BigNumber$BigNumberException"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Divides"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Divides$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Divides$BigIntDivides"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Divides$IntDivides"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Goldbach"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Goldbach$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.MillerRabin"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.MillerRabin$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Prime"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Prime$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.PrimeException"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.PrimeException$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.PrimePower"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.PrimePower$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Primes"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Primes$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.RandomState"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.RandomState$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.WithFuzziness$"),

    // #640: the fuzz model moves from core.numerical to core.inner, which is step 2 of #631.
    // Fuzziness, Fuzz, RelativeFuzz, AbsoluteFuzz, Shape, Box, Gaussian, Trapezoid, HasValue,
    // HasValueDouble and the WithFuzziness trait say nothing about Number, Field or Real, and
    // core.inner's own ProtoNumber alias already assumed they would be reachable from below.
    // The IncompatibleMethTypeProblem and MissingTypesProblem entries are the signatures and
    // supertypes of everything that takes or returns one of them, which is most of the tower.
    //
    // HasValueNumber goes rather than moving: its own scaladoc said "Not used at present" and
    // nothing referred to it. FuzzyNumberException moves to core.misc beside CoreException, as
    // #632 did for that one. DoublePrecisionTolerance moves from the core.numerical package
    // object to core.inner's, because the fuzz model is its only caller.
    //
    // NOTE what did NOT move: the two `~` extensions, which return a Number and so cannot live
    // below it. They go back to `object Number` -- see the #617/#621 note above. That loses the
    // adjacency with lastPlaceDigits that #619 asked for, so a NOTE in each place now carries
    // the Box-versus-Gaussian contrast that the adjacency used to show.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.package.DoublePrecisionTolerance()Double"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyDouble.addFuzz(com.phasmidsoftware.number.core.numerical.Fuzziness)com.phasmidsoftware.number.core.numerical.Fuzz"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyDouble.noFuzz(com.phasmidsoftware.number.core.numerical.HasValue)com.phasmidsoftware.number.core.numerical.Fuzziness"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber.addFuzz(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.Fuzziness)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.GeneralNumber.addFuzz(com.phasmidsoftware.number.core.numerical.Fuzziness)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.GeneralNumber.noFuzz(com.phasmidsoftware.number.core.numerical.HasValue)com.phasmidsoftware.number.core.numerical.Fuzziness"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.Number.create(scala.util.Either,com.phasmidsoftware.number.core.numerical.Fuzziness)com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.Series.composeFuzz(Double,scala.util.Try,com.phasmidsoftware.number.core.numerical.HasValue)scala.util.Try"),
    ProblemFilters.exclude[InheritedNewAbstractMethodProblem]("com.phasmidsoftware.number.algebra.eager.Functional.fuzz()scala.Option"),
    ProblemFilters.exclude[InheritedNewAbstractMethodProblem]("com.phasmidsoftware.number.algebra.eager.Number.fuzz()scala.Option"),
    ProblemFilters.exclude[InheritedNewAbstractMethodProblem]("com.phasmidsoftware.number.algebra.eager.Radians.fuzz()scala.Option"),
    ProblemFilters.exclude[InheritedNewAbstractMethodProblem]("com.phasmidsoftware.number.algebra.eager.Scalar.fuzz()scala.Option"),
    ProblemFilters.exclude[InheritedNewAbstractMethodProblem]("com.phasmidsoftware.number.algebra.eager.Structure.fuzz()scala.Option"),
    ProblemFilters.exclude[InheritedNewAbstractMethodProblem]("com.phasmidsoftware.number.algebra.eager.Transformed.fuzz()scala.Option"),
    ProblemFilters.exclude[InheritedNewAbstractMethodProblem]("com.phasmidsoftware.number.core.numerical.Number.addFuzz(com.phasmidsoftware.number.core.inner.Fuzziness)com.phasmidsoftware.number.core.inner.Fuzz"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.AbsoluteFuzz"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.AbsoluteFuzz$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Box"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Box$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Fuzz"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Fuzziness"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Fuzziness$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumberException"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumberException$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Gaussian"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Gaussian$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.HasValue"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.HasValue$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.HasValue$DoubleHasValue$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.HasValueDouble"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.HasValueNumber"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.RelativeFuzz"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.RelativeFuzz$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Shape"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Trapezoid"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Trapezoid$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.WithFuzziness"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Angle"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.BinaryExponential"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Exact"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.ExactNumber"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Exponential"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Functional"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.InversePower"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.NaturalExponential"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.NoScalar$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Number"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Radians"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.RationalNumber"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Real"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Real$Infinity$"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Scalar"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Structure"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.Transformed"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.algebra.eager.WholeNumber"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.numerical.ExactNumber"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.numerical.FuzzyDouble"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.numerical.FuzzyNumber"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.numerical.GeneralNumber"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.numerical.Number"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.parse.BaseNumberParser$NumberWithFuzziness"),



    // #641: LazyNumber and LazyFunction move from core.misc to core.inner, taking core's largest
    // strong component from three packages to two. core.misc is meant to be the dependency-free
    // utility layer, and these two files were the only members of it that were not: both import
    // Rational, and nothing else in core.misc does.
    //
    // NOTE nothing is deleted. The issue proposed deleting them on a scan that reported no tests;
    // the scan matched whole words, so LazyFunctionSpec was invisible to it. There are three
    // suites, and they move too. Nothing anywhere depends on these files, so they could sit at
    // any layer at or above inner; inner is the lowest that can hold them.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.AndThen"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.AndThen$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Composed"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Composed$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.ComposedDifferentiable"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.ComposedDifferentiable$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.DifferentiableFunction"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Exp"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Exp$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.ExpDifferentiable"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.ExpDifferentiable$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Identity"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Identity$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Known"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.KnownDifferentiableFunction"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyDouble"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyDouble$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyFunction"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyFunction$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyFunction$DoubleLazyFunction$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyFunction$FuzzyLazyFunction$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyFunction$IntLazyFunction$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyFunction$RationalLazyFunction$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyFuzzy"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyFuzzy$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyNumber"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyNumber$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyNumber$DoubleIsLazyNumber$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyNumber$FuzzyIsLazyNumber$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyNumber$RationalIsLazyNumber$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyRational"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.LazyRational$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Named"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Named$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Product"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Product$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Sum"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Sum$"),

    // #643: each type-specific parser moves into the package of the type it parses, which is
    // step 3 of #631 -- and it replaces the step 3 that issue describes. The Field edges turn
    // out not to be the binding constraint; these are. Measured over the import graph, the
    // largest strong component in core was all five of its packages, and deleting every
    // core.inner -> core.numerical edge left it intact, because every cycle also ran through
    // core.parse: core.numerical <-> core.parse, core.inner <-> core.parse, core.mill <->
    // core.parse. This change takes that component from five packages to three.
    //
    // RationalParser and ExpressionParserNumeric go to core.inner; NumberParser and
    // ComplexParser to core.numerical; MillParser and ShuntingYardParser to core.mill.
    // SignificantSpaceParsers and ExpressionParser stay, because they parse nothing in
    // particular and depend on nothing in the project, so core.parse becomes the generic
    // parsing toolkit and sits at the bottom beside core.misc.
    //
    // NOTE this does not undo #396, which was about which MODULE holds the shared parsers.
    // core.parse is still that home; it just no longer holds the per-type ones.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseMillParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseMillParser$AnadicTerm"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseMillParser$AnadicTerm$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseMillParser$MonadicTerm"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseMillParser$MonadicTerm$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseMillParser$Term"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseNumberParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseNumberParser$NumberWithFuzziness"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseNumberParser$NumberWithFuzziness$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseRationalParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseRationalParser$RatioNumber"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseRationalParser$RatioNumber$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseRationalParser$RealNumber"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseRationalParser$RealNumber$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseRationalParser$WholeNumber"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.BaseRationalParser$WholeNumber$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.ComplexParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.ComplexParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.DoubleExpressionParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.DoubleExpressionParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.ExpressionParserNumeric"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.IntExpressionParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.IntExpressionParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.MillParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.MillParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.NumberParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.NumberParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.RationalExpressionParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.RationalExpressionParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.RationalParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.RationalParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.RationalParserException"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.RationalParserException$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.RepeatingDecimal"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.RepeatingDecimal$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.ShuntingYardParser"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.ShuntingYardParser$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.ShuntingYardParser$InfixToken"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.ShuntingYardParser$InfixToken$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.ShuntingYardParser$ShuntingYard"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.ShuntingYardParser$ShuntingYard$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.ValuableNumber"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.VulgarFractionNumber"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.parse.VulgarFractionNumber$"),

    // #396: the four duplicated parsers in expression.parse are deleted and core.parse is
    // un-deprecated. Every file in core.parse has carried a @deprecated since 1.6.5 pointing at
    // the expression copy, but the module graph is core <- algebra <- expression and every caller
    // sits below expression, so the advice was unachievable for everyone it applied to. Shared
    // code belongs in the lowest module that needs it, so expression's RationalParser,
    // ComplexParser, NumberParser and SignificantSpaceParsers go and expression uses core's.
    //
    // NOTE MillParser, ShuntingYardParser and ExpressionParser survive in both modules, because
    // those genuinely differ -- core's build a CoreMill, expression's a Mill. The three
    // MissingTypesProblem entries below are those three losing the deleted expression supertypes
    // and gaining core's in their place.
   ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.parse.BaseMillParser"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseNumberParser"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseNumberParser$NumberWithFuzziness"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseNumberParser$NumberWithFuzziness$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseNumberParser$WithFuzziness"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseRationalParser"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseRationalParser$RatioNumber"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseRationalParser$RatioNumber$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseRationalParser$RealNumber"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseRationalParser$RealNumber$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseRationalParser$WholeNumber"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.BaseRationalParser$WholeNumber$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ComplexParser"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ComplexParser$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.LogDebug"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.LogDebug$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.LogInfo"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.LogInfo$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.LogLevel"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.LogLevel$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.LogOff"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.LogOff$"),
   ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.parse.MillParser$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.NumberParser"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.NumberParser$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.RationalParser"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.RationalParser$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.RationalParserException"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.RationalParserException$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.RepeatingDecimal"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.RepeatingDecimal$"),
   ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.expression.parse.ShuntingYardParser$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.SignificantSpaceParserException"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.SignificantSpaceParserException$"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.SignificantSpaceParsers"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.SignificantSpaceParsers$ParserOps"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.SignificantSpaceParsers$ParserOptionOps"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.SignificantSpaceParsers$RegexOps"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.ValuableNumber"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.VulgarFractionNumber"),
   ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.expression.parse.VulgarFractionNumber$"),

    // #582: core.misc.FP absorbs algebra.util.FP, which is deleted along with the Converters and
    // TryUsing objects beside it. `fail` now returns a Try rather than a function (`failF` is the
    // function form), and `toOption` takes its argument by name.
    //
    // NOTE the currying of toTry, toTryWithThrowable and recover is NOT in this list, and needs no
    // filter: Scala compiles multiple parameter lists into one JVM method, so those three keep
    // their erased signatures. They are a source break only -- which is still a break, and still
    // wants the minor version and the release note.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.util.FP"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.util.FP$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.util.Converters"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.util.Converters$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.util.TryUsing"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.util.TryUsing$"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.misc.FP.fail(java.lang.String)scala.Function1"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.misc.FP.fail(java.lang.Throwable)scala.Function1"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.misc.FP.toOption(scala.util.Try)scala.Option"),

    // #147's question, answered here: TryUsing's Try-taking overload of `apply` is now `tryIt`,
    // and takes its Try by name. It could not stay an overload and become non-strict, because a
    // by-name parameter erases to Function0 and the two `apply`s would then collide after erasure.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.TryUsing.apply(scala.util.Try,scala.Function1,scala.util.Using#Releasable)scala.util.Try"),

    // ALREADY ON MAIN when MiMa was added, and unnoticed because nothing was checking: the
    // implicit class Rational.RationalHelper became the extension method `r` (d0618999), and
    // Number.FuzzOps / Number.FuzzStringOps became extensions (#617, #621).
    // All three are binary breaks against 1.11.0, and all three belong to this same 1.12.0.
    //
    // NOTE the two `~` extensions went to Fuzziness when #617 and #621 made that change, and
    // #640 below brings them back to `object Number`. Both hops are inside this unpublished
    // window, so against 1.11.0 there is still exactly one break each -- the implicit class.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.inner.Rational$RationalHelper"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.inner.Rational$RationalHelper$"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.RationalHelper(scala.StringContext)scala.StringContext"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Number$FuzzOps"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.Number$FuzzStringOps"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Number.FuzzOps(Double)com.phasmidsoftware.number.core.numerical.Number#FuzzOps"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Number.FuzzStringOps(java.lang.String)com.phasmidsoftware.number.core.numerical.Number#FuzzStringOps"),

    // #248, #291, #295: the Markov constant is no longer an input to the epsilon-driven methods of
    // ConFrac and ContinuedFraction. The gap between successive convergents (ConFrac.errorBounds)
    // is a bound at every step, where the Hurwitz estimate it replaces was not one at all, so the
    // `markov` parameter has nothing left to do and is gone from both types and from Evaluatable.
    // ContinuedFraction.Hurwitz survives: it is a mathematical constant, not a tuning knob.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ConFrac.toRational(Double,Double)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ConFrac.toDouble(Double,Double)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ConFrac.hurwitz(Double,Double,com.phasmidsoftware.number.core.inner.Rational)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ContinuedFraction.this(com.phasmidsoftware.number.core.misc.ConFrac,Boolean,Double)Unit"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ContinuedFraction.markov()Double"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ContinuedFraction.copy(com.phasmidsoftware.number.core.misc.ConFrac,Boolean,Double)com.phasmidsoftware.number.core.misc.ContinuedFraction"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ContinuedFraction.copy$default$3()Double"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ContinuedFraction._3()Double"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ContinuedFraction.apply(com.phasmidsoftware.number.core.misc.ConFrac,Boolean,Double)com.phasmidsoftware.number.core.misc.ContinuedFraction"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ContinuedFraction.<init>$default$3()Double"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ContinuedFraction.apply(scala.collection.immutable.LazyList,Boolean,Double)com.phasmidsoftware.number.core.misc.ContinuedFraction"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ContinuedFraction.apply(scala.Function0,Boolean,Double)com.phasmidsoftware.number.core.misc.ContinuedFraction"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ContinuedFraction.createInfiniteWithMarkov(scala.collection.immutable.List,scala.Function1,Double)com.phasmidsoftware.number.core.misc.ContinuedFraction"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ContinuedFraction.createInfiniteWithMarkov(com.phasmidsoftware.number.core.misc.Pair,scala.Function1,Double)com.phasmidsoftware.number.core.misc.ContinuedFraction"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.ContinuedFraction.createInfiniteWithMarkov(scala.collection.immutable.List,Double)com.phasmidsoftware.number.core.misc.ContinuedFraction"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.Evaluatable.toDouble(Double,Double)scala.Option"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.core.misc.Evaluatable.toDouble(Double)scala.Option"),

    // #516: the RationalPowers trait is deleted. Nothing in any module referenced it -- it was
    // declared and never used -- so this removes dead weight from the published surface.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.algebra.core.RationalPowers"),

    // #566: Real.scaleByPi becomes private[eager]. MiMa reports this as "no longer checked" rather
    // than as a missing method, but it is a break for anyone calling it today, which is why it is
    // accepted here rather than merely noted. Nothing outside the eager package used it.
    ProblemFilters.exclude[MethodNoLongerCheckedProblem]("com.phasmidsoftware.number.algebra.eager.Real.scaleByPi()com.phasmidsoftware.number.algebra.eager.Real"),

    // #569: Scalar.scale(Rational) and scale(Int) are gone, replaced by an abstract *(Rational).
    // The distinction worth drawing is between multiplying by a pure number and multiplying two
    // members of an algebra together, and the codebase already draws it by the ARGUMENT type:
    // Scalable[T] declares *(Rational), CanMultiply[T, U] declares *(that: T). `scale` was a third
    // spelling of the first, which existed only because Scalar was not declared Scalable.
    //
    // NOTE scale(Int) has no replacement on Scalar. Scalable already provides a concrete *(Int),
    // so declaring one on Scalar too would make every type extending both inherit two concrete
    // members with the same erased signature. The three call sites that passed an Int now pass a
    // Rational explicitly.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Angle.scale(Int)com.phasmidsoftware.number.algebra.eager.Scalar"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Angle.scale(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.algebra.eager.Angle"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.NoScalar.scale(Int)com.phasmidsoftware.number.algebra.eager.Scalar"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.NoScalar.scale(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.algebra.eager.Scalar"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.RationalNumber.scale(Int)com.phasmidsoftware.number.algebra.eager.Scalar"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Real.scale(Int)com.phasmidsoftware.number.algebra.eager.Scalar"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Real.scale(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.algebra.eager.Scalar"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Scalar.scale(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.algebra.eager.Scalar"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Scalar.scale(Int)com.phasmidsoftware.number.algebra.eager.Scalar"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Scalar.*(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.algebra.eager.Scalar"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.WholeNumber.scale(Int)com.phasmidsoftware.number.algebra.eager.Scalar"),

    // #253: Field no longer extends Ordered[Field]. A field has no intrinsic order -- the complex
    // numbers cannot be ordered compatibly with their arithmetic, and Complex is a Field here --
    // so the three compare(Field) implementations go, and with them the <, >, <=, >= and compareTo
    // that Ordered contributed to every Field. Comparison stays where it is meaningful, on Number,
    // which still extends Ordered[Number], and in the Ordering instances beside it. The
    // MissingTypesProblem entries are Ordered and Comparable leaving each type's hierarchy.
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.<(java.lang.Object)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.>(java.lang.Object)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.<=(java.lang.Object)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.>=(java.lang.Object)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.compareTo(java.lang.Object)Int"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.BaseComplex.compare(com.phasmidsoftware.number.core.numerical.Field)Int"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.numerical.Complex"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.numerical.ComplexCartesian"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.numerical.ComplexPolar"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.numerical.Field"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.GeneralNumber.compare(com.phasmidsoftware.number.core.numerical.Field)Int"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.numerical.Multivariate"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.numerical.Real"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Real.<(java.lang.Object)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Real.>(java.lang.Object)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Real.<=(java.lang.Object)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Real.>=(java.lang.Object)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Real.compareTo(java.lang.Object)Int"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.Real.compare(com.phasmidsoftware.number.core.numerical.Field)Int"),
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.numerical.Real$NaN$"),

    // #632: three moves that take core.misc out of the core dependency knot. CoreException and
    // CoreExceptionWithCause go from core.numerical to core.misc, because they are two
    // dependency-free case classes that happened to be declared at the foot of Number.scala and
    // so dragged the numeric tower into every bottom-level utility that throws one.
    // ContinuedFraction and ConFrac (with Pair, Evaluatable, Takeable, Approximate, CF and
    // ConFracException beside them in that file) go from core.misc to core.inner, beside Rational,
    // with which they are genuinely mutually dependent. Converters and
    // FP.toTryWithRationalException go from core.misc to core.inner, where their call sites are.
    //
    // NOTE every one of these is a MOVE, not a deletion: MiMa sees only the departure, since the
    // arrival is a new class it has no previous version of. The types still exist, under the
    // package names given in docs/HISTORY.md.
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Approximate"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.CF"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.CF$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.ConFrac"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.ConFrac$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.ConFracException"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.ConFracException$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.ContinuedFraction"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.ContinuedFraction$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Converters"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Converters$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Evaluatable"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.misc.FP.toTryWithRationalException(scala.Option,scala.Function0)scala.util.Try"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Pair"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Pair$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.misc.Takeable"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.CoreException"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.CoreException$"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.CoreExceptionWithCause"),
    ProblemFilters.exclude[MissingClassProblem]("com.phasmidsoftware.number.core.numerical.CoreExceptionWithCause$"),

    // #525/#528/#576, the same question recorded in three places: Solution.scale(Rational) is
    // replaced by an abstract *(Rational), finishing for Solution what #569 did for Scalar.
    // QuadraticSolution.scale was literally `*(r)`; LinearSolution.scale was a second copy of
    // the body of its own `*`, differing only in the exception message. Also #559:
    // ExactNumber.scale(Rational) is deleted rather than renamed, because ExactNumber is
    // already Scalable[ExactNumber] and so a rename would collide with the `*` it declares.
    //
    // NOTE the ReversedMissingMethodProblem is the new abstract `*` on the Solution trait:
    // anything outside this build that implemented Solution must now implement it.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Complex.scale(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.algebra.eager.Solution"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.ExactNumber.scale(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.algebra.eager.Number"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.LinearSolution.scale(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.algebra.eager.Solution"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.QuadraticSolution.scale(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.algebra.eager.Solution"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.RationalNumber.scale(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.algebra.eager.Number"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Solution.scale(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.algebra.eager.Solution"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Solution.*(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.algebra.eager.Solution"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.WholeNumber.scale(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.algebra.eager.Number"),
    // #228: the five "do we need this?" methods on Representation, removed. canAdd, canMultiply
    // and canRaise each asked whether two representations were compatible with an operation, and
    // each was superseded by the three-argument add/multiply/raise, which answer the same
    // question by returning None. Their only caller was ExpressionMatchers.representationsMatch,
    // whose only caller was its own spec, so both of those go too (with the deprecated alias
    // factorsMatch). Removing canRaise is what finally takes the exponent: Field out of
    // core.inner, which is the last of #631's Field edges.
    //
    // Also here, and from the same sweep: CoreContext.fieldQualifies and qualifyingField, which
    // had no production caller either. The live equivalents are one level up on
    // algebra.core.Context, as valuableQualifies and qualifyingEagerValue. Note that
    // algebra.core's own contexts extend CoreContext, so MiMa reports the removal there as well.
    //
    // With these gone, Rational extends NumberLike is the only remaining dependency of
    // core.inner on core.numerical, which is what #631 concluded it should be.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.AnyContext.fieldQualifies(com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.AnyContext.qualifyingField(scala.Option)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.AnyRoot.canAdd(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.AnyRoot.canRaise(com.phasmidsoftware.number.core.inner.Representation,com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.AnyRoot.canMultiply(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Composite.canAdd(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Composite.canRaise(com.phasmidsoftware.number.core.inner.Representation,com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Composite.canMultiply(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.CoreContext.fieldQualifies(com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.CoreContext.qualifyingField(scala.Option)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Degree.canAdd(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Degree.canMultiply(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Degree.canRaise(com.phasmidsoftware.number.core.inner.Representation,com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Euler.canAdd(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Euler.canRaise(com.phasmidsoftware.number.core.inner.Representation,com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Euler.canMultiply(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.ImpossibleContext.fieldQualifies(com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.ImpossibleContext.qualifyingField(scala.Option)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Log10.canAdd(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Log10.canRaise(com.phasmidsoftware.number.core.inner.Representation,com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Log10.canMultiply(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Log2.canAdd(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Log2.canRaise(com.phasmidsoftware.number.core.inner.Representation,com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Log2.canMultiply(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Logarithmic.canMultiply(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.NatLog.canAdd(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.NatLog.canRaise(com.phasmidsoftware.number.core.inner.Representation,com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.NatLog.canMultiply(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.NthRoot.canAdd(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.NthRoot.canRaise(com.phasmidsoftware.number.core.inner.Representation,com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.NthRoot.canMultiply(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Percent.canAdd(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Percent.canRaise(com.phasmidsoftware.number.core.inner.Representation,com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Percent.canMultiply(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.PureNumber.canAdd(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.PureNumber.canRaise(com.phasmidsoftware.number.core.inner.Representation,com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.PureNumber.canMultiply(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Radian.canAdd(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Radian.canMultiply(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Radian.canRaise(com.phasmidsoftware.number.core.inner.Representation,com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Representation.canAdd(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Representation.canMultiply(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Representation.canRaise(com.phasmidsoftware.number.core.inner.Representation,com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.RestrictedContext.fieldQualifies(com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.RestrictedContext.qualifyingField(scala.Option)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Scalar.canMultiply(com.phasmidsoftware.number.core.inner.Representation)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.AnyContext.fieldQualifies(com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.AnyContext.qualifyingField(scala.Option)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.ImpossibleContext.fieldQualifies(com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.ImpossibleContext.qualifyingField(scala.Option)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.RestrictedContext.fieldQualifies(com.phasmidsoftware.number.core.numerical.Field)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.RestrictedContext.qualifyingField(scala.Option)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.ExpressionMatchers.representationsMatch(com.phasmidsoftware.number.expression.expr.ExpressionBiFunction,com.phasmidsoftware.number.expression.expr.Expression,com.phasmidsoftware.number.expression.expr.Expression)Boolean"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.expression.expr.ExpressionMatchers.factorsMatch(com.phasmidsoftware.number.expression.expr.ExpressionBiFunction,com.phasmidsoftware.number.expression.expr.Expression,com.phasmidsoftware.number.expression.expr.Expression)Boolean"),
    // #653: Rational no longer extends NumberLike, and no longer declares asNumber. Nothing used
    // a Rational through the trait: the only four sites that could were `case r: Rational`
    // branches inside matches on a NumberLike, each of which became unreachable. asNumber was
    // `Some(this)`, which typechecked only by applying Rational.convertToNumber, so it was a
    // second spelling of a conversion the companion already offers.
    //
    // Seven problems: the lost supertype, asNumber itself, and the five concrete members
    // Rational inherited from NumberLike and never overrode. All of them still COMPILE at a
    // call site, because the implicit conversion supplies a Number and a Number has them, so
    // the break is binary rather than source: existing bytecode calling Rational.show() will
    // not link.
    //
    // NOTE this did NOT make core acyclic and was not expected to: see
    // docs/architecture/package-dependencies.md. convertToNumber sustains the edge on its own.
    ProblemFilters.exclude[MissingTypesProblem]("com.phasmidsoftware.number.core.inner.Rational"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.asNumber()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.maybeFactor()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.asJavaNumber()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.show()java.lang.String"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.memberOf()scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.memberOf(com.phasmidsoftware.number.core.numerical.NumberSet)Boolean"),
    // #657: `Series.convergenceRate: Double` becomes `Series.convergence: Convergence`, and the
    // two case classes that carried the Double in a constructor parameter change with it.
    //
    // The Double was read as `epsilon / convergenceRate`, which is LINEAR in epsilon. That is the
    // right form only for a geometric series. The Basel series is a p-series with p = 2, whose
    // omitted tail goes as the SQUARE ROOT of epsilon; the two curves cross at exactly 1E-6, the
    // one tolerance anybody had tested, and one order either side the stated fuzz was wrong by a
    // factor of 3.2 -- in BOTH directions, so not even conservative. No value of the Double could
    // have fixed it, because the ratio of tail to epsilon is not a constant.
    //
    // Seventeen problems, all of them the same change seen from different angles: the abstract
    // member on the two abstract classes, the concrete one on FiniteSeries and InfiniteSeries,
    // and the generated apply / copy / unapply machinery of the two case classes.
    //
    // NOTE evaluateToTolerance has no production callers -- only Series.scala itself and three
    // test specs -- so nothing in the library depended on the old shape.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.AbstractInfiniteSeries.convergenceRate()Double"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.AbstractInfiniteSeries.convergence()com.phasmidsoftware.number.core.numerical.Convergence"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.AbstractSeries.convergenceRate()Double"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.AbstractSeries.convergence()com.phasmidsoftware.number.core.numerical.Convergence"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.FiniteSeries.convergenceRate()Double"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.InfiniteSeries.this(scala.collection.immutable.LazyList,Double,scala.math.Numeric)Unit"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.numerical.InfiniteSeries.convergenceRate()Double"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.InfiniteSeries.copy(scala.collection.immutable.LazyList,Double,scala.math.Numeric)com.phasmidsoftware.number.core.numerical.InfiniteSeries"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.InfiniteSeries.copy$default$2()Double"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.InfiniteSeries._2()Double"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.InfiniteSeries.apply(scala.collection.immutable.LazyList,Double,scala.math.Numeric)com.phasmidsoftware.number.core.numerical.InfiniteSeries"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.TaylorSeries.this(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.SeriesFunction,scala.Function1,Double)Unit"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.TaylorSeries.convergence()Double"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.TaylorSeries.copy(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.SeriesFunction,scala.Function1,Double)com.phasmidsoftware.number.core.numerical.TaylorSeries"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.TaylorSeries.copy$default$4()Double"),
    ProblemFilters.exclude[IncompatibleResultTypeProblem]("com.phasmidsoftware.number.core.numerical.TaylorSeries._4()Double"),
    ProblemFilters.exclude[IncompatibleMethTypeProblem]("com.phasmidsoftware.number.core.numerical.TaylorSeries.apply(com.phasmidsoftware.number.core.numerical.Number,com.phasmidsoftware.number.core.numerical.SeriesFunction,scala.Function1,Double)com.phasmidsoftware.number.core.numerical.TaylorSeries"),
    // #652: the implicit `Rational => Number` moves out of `object Rational` and up into
    // `object Number`, as `rationalToNumber`. That one method was the last edge from core.inner
    // to core.numerical, and removing it makes `core` acyclic for the first time.
    //
    // This is a SOURCE break as well as a binary one, and not a symmetrical one. `val n: Number =
    // someRational` still compiles: the conversion is in the companion of the TARGET type, which
    // is in implicit scope when the expected type is known. `someRational.sin` does not, because
    // when a conversion is sought to supply a missing MEMBER there is no expected type, so the
    // compiler can only look in the companion of the SOURCE type. Call sites of that second kind
    // need `import com.phasmidsoftware.number.core.numerical.Number.rationalToNumber`; there were
    // ten of them in this repository, six in main and four in tests.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.core.inner.Rational.convertToNumber(com.phasmidsoftware.number.core.inner.Rational)com.phasmidsoftware.number.core.numerical.Number"),
    // #512: `CanAdd.plus(that: Structure): Option[T]` is retired in favour of `+`. It converted
    // its ARGUMENT to the RECEIVER's type, which can only narrow, so it answered None where `+`
    // widens and succeeds -- which made `Angle` addition non-commutative. Six filters because the
    // method was concrete on the trait, so every implementor carries an inherited copy in its own
    // bytecode: CanAdd itself plus Angle, Exponential, RationalNumber, Real and WholeNumber.
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.core.CanAdd.plus(com.phasmidsoftware.number.algebra.eager.Structure,algebra.ring.AdditiveCommutativeMonoid)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Angle.plus(com.phasmidsoftware.number.algebra.eager.Structure,algebra.ring.AdditiveCommutativeMonoid)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Exponential.plus(com.phasmidsoftware.number.algebra.eager.Structure,algebra.ring.AdditiveCommutativeMonoid)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.RationalNumber.plus(com.phasmidsoftware.number.algebra.eager.Structure,algebra.ring.AdditiveCommutativeMonoid)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.Real.plus(com.phasmidsoftware.number.algebra.eager.Structure,algebra.ring.AdditiveCommutativeMonoid)scala.Option"),
    ProblemFilters.exclude[DirectMissingMethodProblem]("com.phasmidsoftware.number.algebra.eager.WholeNumber.plus(com.phasmidsoftware.number.algebra.eager.Structure,algebra.ring.AdditiveCommutativeMonoid)scala.Option"),
    // #677: `RealAlgebraicInstances` gains a `Field[Real]`. The instance was blocked on #665, an
    // arithmetic defect in `Number` that made one of the 57 field laws fail; with that fixed all
    // 57 pass, so the instance is declared and `RealAlgebraicInstancesLawSpec` checks `field`
    // rather than `commutativeRing`. The break is that `RealAlgebraicInstances` is a TRAIT, so a
    // new implicit val is a new abstract member for anyone who has mixed it in: their class
    // predates the member and does not implement it. That is the usual cost of a val on a trait,
    // and it is a minor release.
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.cats.RealAlgebraicInstances.realField()algebra.ring.Field"),
    ProblemFilters.exclude[ReversedMissingMethodProblem]("com.phasmidsoftware.number.cats.RealAlgebraicInstances.com$phasmidsoftware$number$cats$RealAlgebraicInstances$_setter_$realField_=(algebra.ring.Field)Unit")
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
  .aggregate(core, algebra, expression, parse, dimensions, top)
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
    // The graph is read from the compiled classes, not from import clauses: core.mill names
    // nothing from core.parse or core.inner and still depends on both, through forwarders for
    // members inherited down the parser tower. See project/PackageGraph.scala and
    // docs/architecture/package-dependencies.md.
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
      Set("expression.algebraic", "expression.expr"),
      // The same parser-beside-its-type knot that #643 untied inside core, still tied in
      // expression: Mill.parse(String) goes through MillParser, which builds a Mill.
      Set("expression.mill", "expression.parse")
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
      "org.typelevel" %% "spire" % "0.18.0",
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
      "org.scalacheck" %% "scalacheck" % "1.19.0" % "test", // This is used for testing Rational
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
      "org.scalacheck" %% "scalacheck" % "1.19.0" % "test",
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
