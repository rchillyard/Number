/*
 * Copyright (c) 2025. Phasmid Software
 */

package com.phasmidsoftware.number.core.parse

import com.phasmidsoftware.number.core.parse.{SignificantSpaceParserException, SignificantSpaceParsers}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should
import scala.util.{Failure, Success}

class SignificantSpaceParsersSpec extends AnyFlatSpec with should.Matchers {

  behavior of "SignificantSpaceParsers"

  private val ssp: SignificantSpaceParsers = new SignificantSpaceParsers {}

  it should "stringParser" in {
    class Tester extends SignificantSpaceParsers {
      def y: Parser[String] = "y".r :| "y"
    }
    val p = new Tester()
    p.stringParser(p.y, "y") should matchPattern { case Success("y") => }
  }

  it should "match for RegexOps" in {
    val q: ssp.Parser[String] = ssp.RegexOps("Hello".r) :| "hello"
    ssp.stringParser(q, "Hello") should matchPattern { case Success(_) => }
  }

  it should "fail for RegexOps" in {
    val q: ssp.Parser[String] = ssp.RegexOps("hello".r) :| "hello"
    val triedString = ssp.stringParser(q, "Hello")
    triedString should matchPattern { case Failure(SignificantSpaceParserException("""hello did not match "Hello" at offset 0""")) => }
  }

  it should "ParserOps" in {
    class Tester extends SignificantSpaceParsers {
      def yy: Parser[String ~ String] = y ~ y :| "yy"

      def y: Parser[String] = "y".r :| "y"
    }
    val p = new Tester()
    p.parseAll(p.yy, "y") should matchPattern { case p.Failure("y", _) => }
  }

  it should "ParserOptionOps 1" in {
    class Tester extends SignificantSpaceParsers {
      def test1: Parser[String] = x ?? y :| "test1"

      def x: Parser[Option[String]] = opt("x") :| "x"

      def y: Parser[String] = "y".r :| "y"
    }
    val p = new Tester
    p.parseAll(p.test1, "y") should matchPattern { case p.Success(_, _) => }
    p.parseAll(p.test1, "z") should matchPattern { case p.Failure(_, _) => }
  }

  it should "ParserOptionOps 2" in {
    class Tester extends SignificantSpaceParsers {
      def test1: Parser[Either[Int, String]] = x ?| y :| "test1"

      def x: Parser[Option[String]] = opt("x") :| "x"

      def y: Parser[Int] = """\d+""".r :| "y" ^^ (_.toInt)
    }
    val p = new Tester
    p.parseAll(p.test1, "1") should matchPattern { case p.Success(_, _) => }
    p.parseAll(p.test1, "z") should matchPattern { case p.Failure(_, _) => }
  }

  it should "trim" in {
    class Tester extends SignificantSpaceParsers {
      def trimmedY: Parser[String] = trim(y) :| "trimmedY"

      def y: Parser[String] = "y".r :| "y"
    }
    val p = new Tester()
    p.stringParser(p.trimmedY,
      """y
        |""".stripMargin) should matchPattern { case Success("y") => }
    p.stringParser(p.y,
      """y
        |""".stripMargin) should matchPattern { case Failure(_) => }
  }

  it should "repSepSp" in {
    class Tester extends SignificantSpaceParsers {
      def ys: Parser[List[String]] = repSepSp(y) :| "ys"

      def y: Parser[String] = "y".r :| "y"
    }
    val p = new Tester()
    p.stringParser(p.ys, "y y".stripMargin) should matchPattern { case Success(List("y", "y")) => }
  }

  behavior of "logging (#868)"

  it should "read its level from number.logging.core-parsers, off by default" in {
    com.typesafe.config.ConfigFactory.load().getString("number.logging.core-parsers") shouldBe "off"
    LogLevel.ll shouldBe LogOff
  }

  it should "trace through SLF4J, and print nothing, at every level" in {
    import ch.qos.logback.classic.{Level, Logger}
    import ch.qos.logback.classic.spi.ILoggingEvent
    import ch.qos.logback.core.read.ListAppender
    import scala.jdk.CollectionConverters.*
    class Tester(implicit val level: LogLevel) extends SignificantSpaceParsers {
      def y: Parser[String] = "y".r :| "y"
    }
    def trace(level: LogLevel): (Seq[String], String) = {
      val logger = org.slf4j.LoggerFactory.getLogger(classOf[Tester]).asInstanceOf[Logger]
      val appender = new ListAppender[ILoggingEvent]()
      appender.start()
      logger.addAppender(appender)
      logger.setLevel(Level.DEBUG)
      val out = new java.io.ByteArrayOutputStream()
      try {
        Console.withOut(out) {
          val p = new Tester()(using level)
          p.stringParser(p.y, "y") should matchPattern { case Success("y") => }
        }
        (appender.list.asScala.toSeq.map(e => s"${e.getLevel} ${e.getFormattedMessage}"), out.toString)
      }
      finally logger.detachAppender(appender): Unit
    }
    trace(LogOff) shouldBe(Nil, "")
    trace(LogInfo) shouldBe(Seq("INFO y: matched y"), "")
    val (debug, printed) = trace(LogDebug)
    printed shouldBe ""
    debug.map(_.takeWhile(_ != ' ')).distinct shouldBe Seq("DEBUG")
    debug.exists(_.contains("trying y")) shouldBe true
  }
}
