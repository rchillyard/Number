package com.phasmidsoftware.number.core.numerical

import com.phasmidsoftware.number.core.inner.*
import com.phasmidsoftware.number.core.inner.Rational.r
import com.phasmidsoftware.number.core.numerical.Constants.{gammaDigits, phiDigits}
import com.phasmidsoftware.number.core.numerical.Field.convertToNumber
import com.phasmidsoftware.number.core.inner.Fuzziness.showPercentage
import com.phasmidsoftware.number.core.misc.CoreException
import com.phasmidsoftware.number.core.numerical.FuzzyNumber.{negate, twoPi}
import org.scalactic.Equality
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should

import scala.concurrent.duration.*
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.util.{Success, Try}

class FuzzyNumberSpec extends AnyFlatSpec with should.Matchers {

  implicit object FuzzyNumberEquality extends Equality[FuzzyNumber] {
    def areEqual(a: FuzzyNumber, b: Any): Boolean = b match {
      case n: FuzzyNumber => a.compare(n) == 0
      case _ => false
    }
  }

  private val sMu = "1836.15267343(11)" // (dimensionless)

  // A hang must fail the test, not stall the build (#877, #878). failAfter runs the call on the
  // test's own thread and cannot end a loop that ignores interruption, so the call runs in a Future
  // instead; a hung one is abandoned at the deadline on one of the global pool's daemon threads.
  private def within[T](seconds: Int)(f: => T): T =
    Await.result(Future(f)(using ExecutionContext.global), seconds.seconds)

  behavior of "create"
  it should "yield 1 with absolute fuzz" in {
    val target = FuzzyNumber.create(Right(1), AbsoluteFuzz(0.01, Box))
    target should matchPattern { case FuzzyNumber(_, _, _) => }
    target.nominalValue should matchPattern { case Left(Left(Some(_))) => }
    target.fuzz shouldBe Some(AbsoluteFuzz(0.01, Box))
  }
  it should "yield 1 with relative fuzz" in {
    val target = FuzzyNumber.create(Right(1), RelativeFuzz(0.01, Box))
    target should matchPattern { case FuzzyNumber(_, _, _) => }
    target.nominalValue should matchPattern { case Left(Left(Some(_))) => }
    target.fuzz shouldBe Some(RelativeFuzz(0.01, Box))
  }

  behavior of "Fuzz.toString"
  it should "work for 1/0.5/Box" in {
    val target = AbsoluteFuzz(0.5, Box)
    target.getQualifiedString(1) shouldBe(true, "1.0[5]")
  }
  it should "work for 1/0.005/Box" in {
    val target = AbsoluteFuzz(0.005, Box)
    target.getQualifiedString(1) shouldBe(true, "1.000[5]")
  }
  it should "work for 1/0.5/Gaussian" in {
    val target = AbsoluteFuzz(0.5, Gaussian)
    target.getQualifiedString(1) shouldBe(true, "1.0(5)") // #1082: one digit states 0.5 exactly; #203 made it "1.00(50)"
  }
  it should "work for 1/0.005/Gaussian" in {
    val target = AbsoluteFuzz(0.005, Gaussian)
    target.getQualifiedString(1) shouldBe(true, "1.000(5)") // #1082: one digit states 0.005 exactly; #203 made it "1.0000(50)"
  }

  behavior of "parse"
  it should "work for 1.*" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1.*")
    xy.get shouldBe FuzzyNumber.create(Right(1), AbsoluteFuzz(0.5, Box))
  }
  it should "work for 1.00(5)" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1.00(5)")
    xy.get shouldBe FuzzyNumber.create(Right(1), AbsoluteFuzz(0.05, Gaussian))
  }
  it should "work for 1.000(50)" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1.000(50)")
    xy.get shouldBe FuzzyNumber.create(Right(1), AbsoluteFuzz(0.05, Gaussian))
  }
  it should "work for 1.00(05)" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1.00(05)")
    xy.get shouldBe FuzzyNumber.create(Right(1), AbsoluteFuzz(0.05, Gaussian))
  }
  it should "parse gamma" in {
    val zy = FuzzyNumber.parse(gammaDigits)
    zy should matchPattern { case Success(_) => }
    val z = zy.get
    z.isExact shouldBe false
    z.nominalValue should matchPattern { case Left(Left(Some(_))) => }
    // NOTE the 50 decimal places say 5.0E-51, and #666's floor raises that to half an ULP of the
    // Double the value is held in. The stated uncertainty and the value now agree.
    z.fuzz.get shouldBe AbsoluteFuzz(math.ulp(0.5772156649015329) / 2, Box)
    z.fuzz.get shouldBe AbsoluteFuzz(5.551115123125783E-17, Box)
    z.toNominalDouble.get shouldBe 0.5772156649015329 +- 1E-14
    // NOTE this used to assert a Rational nominalValue, with a note saying that forcing gamma to
    // a Double would "lose most of the 50 places of decimals". That is now what happens (#682:
    // a fuzzy Number always carries a Double). Nothing in the suite consumed the extra digits --
    // `Constants.gamma.render` already truncated to 17 significant figures, as ConstantsSpec's
    // "have gamma" asserts and as is unchanged -- but the loss is real and it is the one place
    // where the invariant costs something rather than buying something.
    //
    // It left gamma stating a fuzz its value cannot support: AbsoluteFuzz(5.0E-51) on a Double
    // whose own ULP is 1.1E-16. That part is fixed, and generically rather than by restating the
    // constant: #666's floor forbids ANY Double-backed fuzz finer than half an ULP, which is
    // option 3 of the four #689 lists. The same goes for phiDigits on the next test, whose 104 places
    // gave AbsoluteFuzz(5.0E-105) -- a trailing `*` is not what makes these fuzzy, the decimal
    // places are.
    //
    // What #689 asks for beyond that is a CAPABILITY, not an honest fuzz: a value shape that can
    // hold 50 true digits, which is neither a Double nor a Rational. The floor does not restore
    // it and is not meant to.
  }
  it should "parse phi" in {
    val zy = FuzzyNumber.parse(phiDigits)
    zy should matchPattern { case Success(_) => }
    val z = zy.get
    z.isExact shouldBe false
    // NOTE as for gamma above: the 104 places said 5.0E-105, floored to half an ULP by #666.
    z.fuzz.get shouldBe AbsoluteFuzz(1.1102230246251565E-16, Box)
  }
  it should "parse G" in {
    val z = FuzzyNumber.parse("6.67430(15)E-11")
    z should matchPattern { case Success(_) => }
    z.get.isExact shouldBe false
    z.get.fuzz.get shouldBe AbsoluteFuzz(1.5E-15, Gaussian)
  }
  val sAlpha = "0.0072973525693(11)"
  it should "parse alpha" in {
    val z = FuzzyNumber.parse(sAlpha)
    z should matchPattern { case Success(_) => }
    z.get.isExact shouldBe false
    z.get.fuzz.get shouldBe AbsoluteFuzz(1.1E-12, Gaussian)
  }
  it should "parse mu" in {
    val z = FuzzyNumber.parse(sMu)
    z should matchPattern { case Success(_) => }
    z.get.isExact shouldBe false
    z.get.fuzz.get shouldBe AbsoluteFuzz(1.1E-7, Gaussian)
  }

  behavior of "plus"
  it should "add 1 and 2" in {
    val x = FuzzyNumber(Value.fromInt(1), PureNumber, None)
    val z = convertToNumber(x `add` Constants.two)
    z.nominalValue shouldBe Right(3)
    z.rep shouldBe PureNumber
    z.fuzz should matchPattern { case None => }
  }
  it should "add 1.* and 2" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1.*")
    val yy = Success(Constants.two)
    val zy = for (x <- xy; y <- yy) yield convertToNumber(x `add` y)
    zy should matchPattern { case Success(_) => }
    zy.get.nominalValue shouldBe Left(Left(Some(3.0)))
    zy.get.rep shouldBe PureNumber
    zy.get.fuzz should matchPattern { case Some(AbsoluteFuzz(0.5, Box)) => }
  }
  it should "add 1 and 2.*" in {
    val xy = RealField.parse("2.*")
    val yy = Success(FuzzyNumber(1))
    val zy = for (x <- xy; y <- yy) yield convertToNumber(y `add` x)
    zy should matchPattern { case Success(_) => }
    zy.get.nominalValue shouldBe Left(Left(Some(3.0)))
    zy.get.rep shouldBe PureNumber
    zy.get.fuzz should matchPattern { case Some(AbsoluteFuzz(0.5, Box)) => }
  }
  it should "add 1.* and 2.*" in {
    val xy = FuzzyNumber.parse("1.*")
    xy.get.fuzz should matchPattern { case Some(AbsoluteFuzz(0.5, Box)) => }
    xy.get.fuzz.get.normalizeShape should matchPattern { case AbsoluteFuzz(0.2886751345948129, Gaussian) => }
    val yy = FuzzyNumber.parse("2.*")
    yy.get.fuzz should matchPattern { case Some(AbsoluteFuzz(0.5, Box)) => }
    val zy: Try[FuzzyNumber] = for (x <- xy; y <- yy) yield convertToNumber(x `add` RealField(y))
    zy should matchPattern { case Success(_) => }
    zy.get.nominalValue shouldBe Left(Left(Some(3.0)))
    zy.get.rep shouldBe PureNumber
    zy.get.fuzz shouldBe Some(AbsoluteFuzz(1.0, Trapezoid.ofHalfWidths(0.5, 0.5)))
    // NOTE a Trapezoid now prints its RATIO, not its two half-widths, because it no longer
    // carries a scale of its own (#712). The half-widths are 0.5 and 0.5, so the ratio is 1.0.
    zy.get.toString shouldBe "FuzzyNumber(Left(Left(Some(3.0))),,Some(AbsoluteFuzz(1.0,Trapezoid(1.0))))"
    zy.get.render shouldBe "3.00(41)" // #203: was "3.00[41]"
  }

  behavior of "times"
  it should "widen a product by the operation's own rounding (#702)" in {
    // Both operands sit at #666's floor: half an ULP of 1.0, which is one unit roundoff. The
    // product of two such is wider than either, because the multiplication itself rounds.
    // Measured on the previous commit, where a dyadic operation contributed nothing for its own
    // rounding, this was RelativeFuzz(1.5700924586837752E-16) -- the operands and nothing else.
    val one = FuzzyNumber(Value.fromDouble(Some(1.0)), PureNumber, Some(RelativeFuzz(1.0E-16, Box)))
    one.fuzz shouldBe Some(RelativeFuzz(IEEE754.UnitRoundoff.toDouble, Box))
    val z = one.doMultiply(one)
    // NOTE (#706) this was 2.2204460492503136E-16, which is exactly 2u. Three independent
    // perturbations of magnitude u are combined here -- the two operands and the multiplication's
    // own rounding -- and in quadrature that is u*sqrt(3), the value below. The old Rule 1 applied
    // sqrt(2) twice instead, giving 2u: too wide by 2/sqrt(3) = 1.1547.
    // (u*sqrt(3) exactly is 1.9229626863835638E-16; the code reaches it as sqrt(a² + b²) and
    // lands one ULP away, hence the tolerance on the symbolic form.)
    z.fuzz.get.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe (IEEE754.UnitRoundoff.toDouble * math.sqrt(3)) +- 1E-31
    z.fuzz shouldBe Some(RelativeFuzz(1.922962686383564E-16, Box))
  }
  it should "leave an exact result exact (#702)" in {
    // Two exact operands added in Int arithmetic: nothing was rounded, so nothing is owed.
    val x = FuzzyNumber(Value.fromInt(1), PureNumber, None)
    val z = x.doAdd(FuzzyNumber.two)
    z.nominalValue shouldBe Right(3)
    z.fuzz shouldBe None
  }
  it should "multiply 1 and 2" in {
    val x = FuzzyNumber(Value.fromInt(1), PureNumber, None)
    val z: FuzzyNumber = x doMultiply FuzzyNumber.two
    z.nominalValue shouldBe Right(2)
    z.rep shouldBe PureNumber
    z.fuzz should matchPattern { case None => }
  }
  // NOTE these two were commented out because they multiplied through `Literal`/`Expression` and
  // `materialize`, which live above `core` (#610), and because `representation` was renamed to
  // `rep`. The live "multiply 1.* and 2.*" below shows the spelling this module has, and that is
  // what they use now (#677).
  //
  // NOTE the one difference worth recording: `doMultiply` leaves the fuzz RELATIVE, while the
  // `multiply(Field)` path the live test uses leaves it ABSOLUTE. The quantity is the same --
  // relative 0.5 of a value of 2 is absolute 1.0 -- so these normalize to absolute and then
  // assert exactly what the commented tests asserted. That the two multiply paths differ in the
  // shape they leave behind is an inconsistency rather than an error, but it is one that would
  // surprise a caller comparing two fuzz values with `==`. Filed as #680.
  it should "multiply 1.* and 2" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1.*")
    val zy: Try[FuzzyNumber] = for (x <- xy) yield x `doMultiply` FuzzyNumber.two
    zy should matchPattern { case Success(_) => }
    val result = zy.get
    result.nominalValue shouldBe Left(Left(Some(2.0)))
    result.rep shouldBe PureNumber
    result.fuzz.get.normalize(2, relative = false) should matchPattern { case Some(AbsoluteFuzz(1.0, Box)) => }
  }
  it should "multiply 1 and 2.*" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("2.*")
    val zy: Try[FuzzyNumber] = for (x <- xy) yield x `doMultiply` FuzzyNumber.one
    zy should matchPattern { case Success(_) => }
    val result = zy.get
    result.nominalValue shouldBe Left(Left(Some(2.0)))
    result.rep shouldBe PureNumber
    result.fuzz.get.normalize(2, relative = false) should matchPattern { case Some(AbsoluteFuzz(0.5, Box)) => }
  }
  it should "multiply 1.* and 2.*" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1.*")
    val yy = RealField.parse("2.*")
    val zy: Try[Field] = for (x <- xy; y <- yy) yield x.multiply(y)
    zy should matchPattern { case Success(_) => }
    val result = convertToNumber(zy.get)
    result.nominalValue shouldBe Left(Left(Some(2.0)))
    result.rep shouldBe PureNumber
    // NOTE this asserted AbsoluteFuzz(1.5, ...) until #680. The quantity is unchanged -- 0.75 of
    // 2.0 is 1.5 -- but a multiplication is now written in the space it is performed in, by this
    // route and by `doMultiply` alike. The sibling test below reaches the absolute form by asking
    // for it, which is the only way it should be reached.
    result.fuzz shouldBe Some(RelativeFuzz(0.75, Trapezoid.ofHalfWidths(0.25, 0.5)))
  }
  // NOTE the two normalizeShape assertions here are the point of this test, and they needed
  // nothing above `core` in the first place. Only the product did, through `materialize`. The
  // product is the live test above it, so what this adds is the normalized relative fuzz of each
  // operand before multiplying (#677).
  it should "multiply 1.* and 2.* with normalization of fuzz" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1.*")
    xy.get.fuzz.get.normalizeShape.normalize(1, relative = true) should matchPattern { case Some(RelativeFuzz(0.2886751345948129, Gaussian)) => }
    val yy: Try[FuzzyNumber] = FuzzyNumber.parse("2.*")
    yy.get.fuzz.get.normalizeShape.normalize(2, relative = true) should matchPattern { case Some(RelativeFuzz(0.14433756729740646, Gaussian)) => }
    val zy: Try[FuzzyNumber] = for (x <- xy; y <- yy) yield x `doMultiply` y
    zy should matchPattern { case Success(_) => }
    val result = zy.get
    result.nominalValue shouldBe Left(Left(Some(2.0)))
    result.rep shouldBe PureNumber
    // NOTE the SHAPE is unchanged by the conversion, which is the point of #712: it records
    // only the ratio, so it has no scale to be left behind when the magnitude is scaled to 1.5.
    result.fuzz.get.normalize(2, relative = false) shouldBe Some(AbsoluteFuzz(1.5, Trapezoid.ofHalfWidths(0.25, 0.5)))
  }
  // NOTE these are the regression guards for #680. A multiplication is performed in relative
  // space and an addition in absolute space; whichever route the caller takes, the result is
  // written in the space it was computed in. Before the fix, `multiply(Field)` -- which is
  // `doMultiply(n).normalize` -- went on to force the product's fuzz absolute, so the same
  // product read two different ways depending on how it was asked for.
  it should "give the same fuzz by doMultiply and by multiply (#680)" in {
    val x = FuzzyNumber.parse("1.*").get
    val y = FuzzyNumber.parse("2.*").get
    val direct = x `doMultiply` FuzzyNumber.two
    val viaField = convertToNumber(RealField(x).multiply(RealField(FuzzyNumber.two)))
    direct.fuzz shouldBe Some(RelativeFuzz(0.5, Box))
    viaField.fuzz shouldBe direct.fuzz
    val direct2 = x `doMultiply` y
    val viaField2 = convertToNumber(RealField(x).multiply(RealField(y)))
    direct2.fuzz shouldBe Some(RelativeFuzz(0.75, Trapezoid.ofHalfWidths(0.25, 0.5)))
    viaField2.fuzz shouldBe direct2.fuzz
  }

  it should "give the same fuzz by doAdd and by add, in absolute space (#680)" in {
    val x = FuzzyNumber.parse("1.*").get
    val direct = x `doAdd` FuzzyNumber.two
    val viaField = convertToNumber(RealField(x).add(RealField(FuzzyNumber.two)))
    direct.fuzz shouldBe Some(AbsoluteFuzz(0.5, Box))
    viaField.fuzz shouldBe direct.fuzz
  }

  it should "leave a relative fuzz relative through a multiplication (#680)" in {
    val x = FuzzyNumber(Value.fromDouble(Some(4.0)), PureNumber, Some(RelativeFuzz(0.01, Box)))
    (x `doMultiply` FuzzyNumber.two).fuzz shouldBe Some(RelativeFuzz(0.01, Box))
    convertToNumber(RealField(x).multiply(RealField(FuzzyNumber.two))).fuzz shouldBe Some(RelativeFuzz(0.01, Box))
  }

  // NOTE a product of zero is the one case where relative space has nothing to say: the ratio is
  // infinite. Before #680 that is literally what came out -- RelativeFuzz(Infinity) -- and where
  // the product underflowed to zero instead, a relative fuzz claiming the answer was exactly
  // zero. The product is propagated in absolute space instead, where d(xy) = y.dx (+) x.dy, so
  // the answer here is |2| x 0.1.
  it should "state a zero product's fuzz in absolute space (#680)" in {
    val zero = FuzzyNumber(Value.fromDouble(Some(0.0)), PureNumber, Some(AbsoluteFuzz(0.1, Box)))
    val two = FuzzyNumber(Value.fromDouble(Some(2.0)), PureNumber, Some(AbsoluteFuzz(0.1, Box)))
    (zero `doMultiply` two).fuzz shouldBe Some(AbsoluteFuzz(0.2, Box))
    (two `doMultiply` zero).fuzz shouldBe Some(AbsoluteFuzz(0.2, Box))
    (zero `doMultiply` FuzzyNumber.two).fuzz shouldBe Some(AbsoluteFuzz(0.2, Box))
  }

  it should "work for (fuzzy 3)∧2 (i.e. an constant Int power (Box))" in {
    val x: FuzzyNumber = FuzzyNumber(Value.fromInt(3), PureNumber, Some(RelativeFuzz(0.1, Box)))
    val z: FuzzyNumber = x.doMultiply(x)
    z.nominalValue shouldBe Left(Left(Some(9.0)))
    z.rep shouldBe PureNumber
    //    z.fuzz should matchPattern { case Some(RelativeFuzz(0.11547005383792518, Gaussian)) => }
    z.fuzz.get match {
      case RelativeFuzz(m, t: Trapezoid) if t == Trapezoid.ofHalfWidths(0.1, 0.1) => m shouldBe 0.2
      case _ => fail("Unexpected fuzz")
    }
  }

  behavior of "-"
  it should "work for 1.*" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1.*")
    val zy = for (x <- xy) yield convertToNumber(-x)
    zy should matchPattern { case Success(_) => }
    zy.get.nominalValue shouldBe Left(Left(Some(-1.0)))
    zy.get.rep shouldBe PureNumber
    // NOTE the commented-out line that used to sit here, asserting RelativeFuzz, is now the live
    // assertion, and the AbsoluteFuzz one it replaced is gone. The quantity is unchanged --
    // relative 0.5 of a value of 1 is absolute 0.5 -- but negating used to take the Int branch of
    // `transformMonadic`, which copies the operand's fuzz across verbatim, and now takes the
    // Double branch, which normalizes it to relative. That absolute/relative inconsistency is
    // #680, and this moves one more case onto the relative side of it.
    zy.get.fuzz should matchPattern { case Some(RelativeFuzz(0.5, Box)) => }
  }

  behavior of "negate"
  it should "work for 1.*" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1.*")
    val zy = for (x <- xy) yield FuzzyNumber.negate(x)
    zy should matchPattern { case Success(_) => }
    zy.get.nominalValue shouldBe Left(Left(Some(-1.0)))
    zy.get.rep shouldBe PureNumber
    // NOTE as for "-" above: relative rather than absolute now, same quantity (#680).
    zy.get.fuzz should matchPattern { case Some(RelativeFuzz(0.5, Box)) => }
  }

  behavior of "power"
  // NOTE these three were commented out because they raised to a power with `x ∧ 2` and then
  // `materialize`, which is `Expression`'s operator and lives above `core` (#610). `doPower` is
  // the member this module has, as the live "fuzzy Number power" test below shows, and it is the
  // same operation. The first of the three also shares its name with a live test under
  // "times" — that one squares by `doMultiply`, this one by `doPower`, which is the distinction
  // worth keeping, so the names are made to say which is which (#677).
  it should "work for (fuzzy 3) doPower 2 (Box)" in {
    val x: FuzzyNumber = FuzzyNumber(Value.fromInt(3), PureNumber, Some(RelativeFuzz(0.1, Box)))
    val z: FuzzyNumber = x `doPower` 2
    z.nominalValue shouldBe Left(Left(Some(9.0)))
    z.rep shouldBe PureNumber
    z.fuzz.isDefined shouldBe true
    z.fuzz.get.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.2 +- 0.00001
  }
  it should "work for (fuzzy 3) doPower 2 (Gaussian)" in {
    val x: FuzzyNumber = FuzzyNumber(Value.fromInt(3), PureNumber, Some(RelativeFuzz(0.1, Gaussian)))
    val z: FuzzyNumber = x `doPower` 2
    z.nominalValue shouldBe Left(Left(Some(9.0)))
    z.rep shouldBe PureNumber
    z.fuzz should matchPattern { case Some(RelativeFuzz(_, Gaussian)) => }
    z.fuzz.get.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.2 +- 0.00001
  }
  it should "work for 2**2 (i.e. a constant Int power)" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("2.0*")
    xy.get.fuzz should matchPattern { case Some(AbsoluteFuzz(0.05, Box)) => }
    xy.get.fuzz.get.normalizeShape.normalize(1, relative = true) should matchPattern { case Some(RelativeFuzz(0.028867513459481294, Gaussian)) => }
    val zy: Try[FuzzyNumber] = for (x <- xy) yield x `doPower` 2
    zy should matchPattern { case Success(_) => }
    val result: FuzzyNumber = zy.get
    result.nominalValue shouldBe Left(Left(Some(4.0)))
    result.rep shouldBe PureNumber
    result.fuzz.isDefined shouldBe true
    result.fuzz.get.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.05 +- 0.00001
  }
  it should "work for 2**2 (i.e. a fuzzy Number power)" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("2.0*")
    xy.get.fuzz should matchPattern { case Some(AbsoluteFuzz(0.05, Box)) => }
    xy.get.fuzz.get.normalizeShape.normalize(1, relative = true) should matchPattern { case Some(RelativeFuzz(0.028867513459481294, Gaussian)) => }
    val exponent = xy.get
    val zy = for (x <- xy) yield x `doPower` exponent
    zy should matchPattern { case Success(_) => }
    zy.get.nominalValue shouldBe Left(Left(Some(4.0)))
    zy.get.rep shouldBe PureNumber
    zy.get.fuzz should matchPattern { case Some(RelativeFuzz(_, _: Trapezoid)) => }
    zy.get.fuzz.get match {
      // NOTE the half-widths are recovered from the support and the ratio (#712); the values
      // asserted are unchanged, which is the point -- only where they are stored has moved.
      case RelativeFuzz(m, t: Trapezoid) =>
        m shouldBe 0.08465735902799726 +- 0.00000000000000001
        val (x, y) = t.halfWidths(m)
        x shouldBe 0.03465735902799726 +- 0.00000000000000001
        y shouldBe 0.05 +- 0.00000000000000001
      case _ => fail("Unexpected fuzz")
    }
  }

  behavior of "compare"
  it should "find 1.* equivalent to 1.*" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1.*")
    val yy: Try[FuzzyNumber] = FuzzyNumber.parse("1.05*")
    val zy = for (x <- xy; y <- yy) yield FuzzyNumber.NumberIsOrdering.compare(x, y)
    zy should matchPattern { case Success(0) => }
  }
  it should "find 1 smaller than 2" in {
    val xy: Try[FuzzyNumber] = FuzzyNumber.parse("1.*")
    val yy: Try[FuzzyNumber] = FuzzyNumber.parse("2.*")
    val zy = for (x <- xy; y <- yy) yield FuzzyNumber.NumberIsOrdering.compare(x, y)
    zy should matchPattern { case Success(-1) => }
  }

  behavior of "sin"
  it should "work for 0" in {
    val target = FuzzyNumber(0, Radian)
    target.sin shouldBe FuzzyNumber(0, PureNumber)
  }
  it should "work for pi" in {
    val target = FuzzyNumber.pi
    target.sin shouldBe FuzzyNumber(0, PureNumber)
  }
  it should "work for 2pi" in {
    val target = FuzzyNumber.twoPi
    target.sin shouldBe FuzzyNumber(0, PureNumber)
  }
  it should "work for pi/2" in {
    val target = FuzzyNumber.piBy2
    target.sin shouldBe FuzzyNumber(1, PureNumber)
  }
  // NOTE this was commented out because it built 3π/2 as `(ConstPi / 2 * 3).materialize`, which
  // is Expression arithmetic from a module above `core` (#610). A Radian-represented number IS
  // a multiple of pi, so 3π/2 is just `Number(3/2, Radian)` here, with no arithmetic at all —
  // which is the sibling form of the three live tests above (#677).
  it should "work for 3pi/2" in {
    FuzzyNumber(r"3/2", Radian).sin shouldBe FuzzyNumber(-1, PureNumber)
  }
  it should "work for 3.141592653589793" in {
    val target = FuzzyNumber("3.1415926535897932384626433")
    val result = target.sin
    // NOTE until #890 sin(pi) claimed a fuzz of 1.6E-31, and this passed only because the zero test
    // compared a relative wiggle with the value (#889). It was pending from #889 to #890.
    result.asInstanceOf[FuzzyNumber].fuzzyCompare(FuzzyNumber.zero) shouldBe 0
  }
  it should "work for 3.141592653589793 backwards" in {
    // NOTE this was `pending // Issue #199` as the FIRST statement, which throws immediately, so
    // the assertions below it had never run. Run for the first time, they PASS: whatever #199
    // describes, it does not affect sin at pi. The companion tan test below is still pending, so
    // #199 is real but narrower than the two disabled tests implied.
    val target = FuzzyNumber("3.1415926535897932384626433")
    val result = target.sin
    // NOTE was 0.13161866540416922 until #666. sin of a value this close to pi lands near zero,
    // where the result's fuzz was finer than half an ULP of the result; the floor widens it, and a
    // wider fuzz is less confident of being distinguishable from zero. Lower is the honest answer.
    // NOTE (#706) was 0.09328109176797413, and this is the one figure in that change that moves
    // UP, because a confidence moves inversely to the width it is computed from: Rule 1 no longer
    // inflates by sqrt(2), the fuzz narrows, and a narrower fuzz is MORE confident of being
    // distinguishable from zero. It does not return to the pre-#666 value, since the floor stands.
    // NOTE (#887) the figure pinned here was 0.1308170195980384, a coverage; and (#890) it rested
    // on a fuzz 10^15 times too fine, hidden by #889.
    // NOTE (#897) was 0.54308737490687948: the sine was taken of 1.0 in Radian, whose half ULP in units
    // of pi, pi 2^-53 = 3.488E-16 radians, is wider than the argument's own fuzz.
    // DERIVED: Math.sin is called on the Double 3.141592653589793 itself, whose fuzz is its half ULP,
    // 2^-52 = 2.22E-16, a Box; |cos pi| = 1 carries it to the sine unchanged. Its Gaussian equivalent
    // has sigma 1.282E-16, and sin(3.141592653589793) = 1.2246E-16 is 0.955 sigma out.
    // Wolfram: 1 - Erf[1.2246467991473532*^-16/((2^-52/Sqrt[3]) Sqrt[2])] = 0.33943548683286199
    result.thresholdConfidence.get shouldBe 0.33943548683286199 +- 1E-9
    FuzzyNumber.zero.asInstanceOf[FuzzyNumber].fuzzyCompare(result) shouldBe 0
  }

  it should "carry the fuzz of its argument through the derivative, cos x (#890)" in {
    def absoluteFuzz(n: FuzzyNumber): Double =
      n.fuzz.flatMap(_.normalize(n.toNominalDouble.get, relative = false)).map(f => f.asInstanceOf[AbsoluteFuzz[Double]].magnitude).get
    // NOTE until #890 the derivative was taken at x in units of pi, and (#892) the fuzz was not
    // scaled into those units: sin(0.5 ± 0.1) claimed ± 0.30 and sin(pi) ± 1.6E-31.
    // NOTE (#896) each now includes the second-order term |sin x| sigma^2 / sqrt 2 in quadrature; first order
    // alone was |cos x| 0.1, 0.08775825618903728 and 0.05403023058681398. The true standard deviation of
    // sin(0.5 + X), X ~ N(0, 0.01), is 0.087386 (Wolfram: Sqrt[(1 - Cos[1] Exp[-2/100])/2 - Sin[1/2]^2 Exp[-1/100]]).
    // Wolfram: Sqrt[(Cos[1/2] 1/10)^2 + (Sin[1/2] (1/100)/Sqrt[2])^2] = 0.087823709621570843
    absoluteFuzz(FuzzyNumber("0.5(1)").sin) shouldBe 0.087823709621570843 +- 1E-12
    // Wolfram: Sqrt[(Cos[1] 1/10)^2 + (Sin[1] (1/100)/Sqrt[2])^2] = 0.054356871581962539
    absoluteFuzz(FuzzyNumber("1.0(1)").sin) shouldBe 0.054356871581962539 +- 1E-12
    // DERIVED: |cos 3.14159| 1E-5 = 9.999999999964793E-6
    absoluteFuzz(FuzzyNumber("3.14159(1)").sin) shouldBe 9.999999999964793E-6 +- 1E-15
  }

  it should "not take an exact Double next to a multiple of pi/2 for that multiple (#895)" in {
    // NOTE until #895 these came out exact: sin(3.141592653589793) was 0, tan(1.5707963267948966) infinite.
    // Each true value is Wolfram's, at the Double itself: N[Sin[SetPrecision[N[Pi], Infinity]], 17].
    val cases = Seq(
      (math.Pi / 2, "cos", 6.123233995736766E-17), // Wolfram: 6.1232339957367659E-17
      (math.Pi / 2, "tan", 1.633123935319537E16), // Wolfram: 1.6331239353195370E16
      (math.Pi, "sin", 1.2246467991473532E-16), // Wolfram: 1.2246467991473532E-16
      (math.Pi, "tan", -1.2246467991473532E-16), // Wolfram: -1.2246467991473532E-16
      (2 * math.Pi, "sin", -2.4492935982947064E-16), // Wolfram: -2.4492935982947064E-16
      (2 * math.Pi, "tan", -2.4492935982947064E-16) // Wolfram: -2.4492935982947064E-16
    )
    for ((x, name, expected) <- cases) {
      val n = FuzzyNumber(Value.fromDouble(Some(x)), PureNumber, None)
      val result = name match {
        case "sin" => n.sin
        case "cos" => n.cos
        case _ => n.tan
      }
      withClue(s"$name($x) = $result: ") {
        result.isExact shouldBe false
        val value = result.toNominalDouble.get
        val halfWidth = result.fuzz.flatMap(_.normalize(value, relative = false)).map(_.asInstanceOf[AbsoluteFuzz[Double]].magnitude).get
        math.abs(value - expected) should be <= halfWidth
      }
    }
    // NOTE sin is exact to the Double here; cos(pi/2) is not, by 6.1E-17, which its fuzz covers (#897).
    FuzzyNumber(Value.fromDouble(Some(math.Pi)), PureNumber, None).sin.toNominalDouble.get shouldBe 1.2246467991473532E-16
  }
  it should "give an exact number scaled by pi the rounding of the division (#895)" in {
    // DERIVED: 3.141592653589793 / Math.PI is exactly 1.0, a rounding whose half ULP is 2^-53.
    FuzzyNumber(Value.fromDouble(Some(math.Pi)), PureNumber, None).scale(Radian).fuzz shouldBe Some(AbsoluteFuzz(math.ulp(1.0) / 2, Box))
    // NOTE a factor that is exact leaves an exact number exact, and so does zero.
    FuzzyNumber(Value.fromDouble(Some(0.5)), PureNumber, None).scale(Percent).isExact shouldBe true
    FuzzyNumber(0).scale(Radian).isExact shouldBe true
  }

  behavior of "trigonometric fuzz (#893, #896, #897, #902)"
  private def halfWidthOf(n: FuzzyNumber): Double =
    n.fuzz.flatMap(_.normalize(n.toNominalDouble.get, relative = false)).map(_.asInstanceOf[AbsoluteFuzz[Double]].magnitude).get
  private def relativeOf(n: FuzzyNumber): Double =
    n.fuzz.flatMap(_.normalize(n.toNominalDouble.get, relative = true)).map(_.asInstanceOf[RelativeFuzz[Double]].tolerance).get
  private def covers(n: FuzzyNumber, truth: Double): Boolean =
    math.abs(n.toNominalDouble.get - truth) <= halfWidthOf(n)

  it should "give tan the fuzz of one operation, not of sin and cos as independent (#893)" in {
    // NOTE until #893 tan was sin / cos, combined in quadrature: sqrt 2 E-6 here, and 0.1913 for 0.5 ± 0.1.
    // DERIVED: d(ln tan x) = 2 dx / sin 2x, so at pi/4 the relative fuzz is 2 sigma = 2E-6.
    val quarter = FuzzyNumber(Value.fromDouble(Some(math.Pi / 4)), PureNumber, Some(AbsoluteFuzz(1.0E-6, Gaussian)))
    relativeOf(quarter.tan) shouldBe 2.0E-6 +- 1E-12
    // Wolfram: Sqrt[((2/10)/Sin[1])^2 + (Sqrt[2] 2 (1/4) Sec[1/2]^2 (4/100)/2)^2] = 0.23838731030328932
    relativeOf(FuzzyNumber("0.5(1)").tan) shouldBe 0.23838731030328932 +- 1E-12
  }

  it should "give a stationary point its second-order fuzz (#896)" in {
    def at(x: Double, sigma: Double, shape: Shape) = FuzzyNumber(Value.fromDouble(Some(x)), PureNumber, Some(AbsoluteFuzz(sigma, shape)))
    // NOTE until #896 each of these claimed only the operation's own rounding, about 7E-16.
    // Wolfram: (1/100)^2/Sqrt[2] = 7.0710678118654752E-5, the standard deviation of 1 - X^2/2
    halfWidthOf(at(math.Pi / 2, 0.01, Gaussian).sin) shouldBe 7.0710678118654752E-5 +- 1E-12
    halfWidthOf(at(math.Pi, 0.01, Gaussian).cos) shouldBe 7.0710678118654752E-5 +- 1E-12
    // DERIVED: a Box's half-width a gives the Box that holds every value of 1 - X^2/2, a^2/2 = 5E-5.
    halfWidthOf(at(math.Pi / 2, 0.01, Box).sin) shouldBe 5.0E-5 +- 1E-12
    // Wolfram: (Cosh[1/100] - 1) Sqrt[2] = 7.0711267376269930E-5
    halfWidthOf(FuzzyNumber("0.00(1)").cosh) shouldBe 7.0711267376269930E-5 +- 1E-15
  }

  it should "propagate the fuzz of a fuzzy zero (#902)" in {
    // NOTE until #902 sin(0 ± 0.1) was 0 with RelativeFuzz(Infinity).
    // Wolfram: Sin[1/10] = 0.099833416646828152, half of sin(0.1) - sin(-0.1)
    val gaussian = FuzzyNumber("0.0(1)").sin
    halfWidthOf(gaussian) shouldBe 0.099833416646828152 +- 1E-15
    gaussian.fuzz.map(_.shape) shouldBe Some(Gaussian)
    FuzzyNumber("0.0[1]").sin.fuzz.map(_.shape) shouldBe Some(Box)
    // NOTE cos(0 ± 0.01) is stationary as well as at zero.
    // Wolfram: (1 - Cos[1/100]) Sqrt[2] = 7.0710088864967946E-5
    halfWidthOf(FuzzyNumber("0.00(1)").cos) shouldBe 7.0710088864967946E-5 +- 1E-15
  }

  it should "compute the trig of an exact argument accurately, and claim what Math makes (#897)" in {
    def exact(x: Double) = FuzzyNumber(Value.fromDouble(Some(x)), PureNumber, None)
    // NOTE until #897 cos(1E6) was wrong by 1.95E-11, computed as a sine in units of pi;
    // sin(1E6) claimed 8.5E-11 where its error is 1.6E-17.
    // Wolfram: Cos[10^6] = 0.93675212753314478694, Sin[10^6] = -0.34999350217129295212, Cos[100] = 0.86231887228768393410
    for ((n, truth) <- Seq(exact(1.0E6).cos -> 0.93675212753314478694, exact(1.0E6).sin -> -0.34999350217129295212, exact(100).cos -> 0.86231887228768393410)) {
      withClue(s"$n: ") {
        math.abs(n.toNominalDouble.get - truth) should be <= math.ulp(truth)
        covers(n, truth) shouldBe true
        relativeOf(n) should be <= 4.0E-16
      }
    }
    // NOTE until #897 cos(1/7 pi) was the exact 9009688679024191/10^16.
    // Wolfram: Cos[Pi/7] = 0.90096886790241912624
    val cosSeventh = FuzzyNumber(Value.fromRational(Rational(1, 7)), Radian, None).cos
    cosSeventh.isExact shouldBe false
    covers(cosSeventh, 0.90096886790241912624) shouldBe true
    // NOTE until #897 this claimed 4E-19, the operation's own term; the rounding of 0.9999 x pi is 700 times that.
    // Wolfram: Sin[Pi SetPrecision[0.9999, Infinity]] = 3.1415926019123197E-4
    covers(FuzzyNumber(Value.fromDouble(Some(0.9999)), Radian, None).sin, 3.1415926019123197E-4) shouldBe true
    // NOTE the rounding of 355/113 to a Double is most of this fuzz: it is within 2.7E-7 of pi.
    // Wolfram: Sin[355/113] = -2.6676418906241915E-7
    covers(FuzzyNumber(Value.fromRational(Rational(355, 113)), PureNumber, None).sin, -2.6676418906241915E-7) shouldBe true
    // NOTE the exact angles stay exact.
    FuzzyNumber(Value.fromRational(Rational(1, 6)), Radian, None).sin shouldBe FuzzyNumber(Rational.half)
    FuzzyNumber(Value.fromRational(Rational(1, 4)), Radian, None).tan shouldBe FuzzyNumber.one
  }

  behavior of "rounding of exact Doubles (#898)"
  private def exactDouble(x: Double) = FuzzyNumber(Value.fromDouble(Some(x)), PureNumber, None)
  it should "record the rounding of a product or sum of exact Doubles" in {
    // NOTE until #898 these were exact: 0.1 x 3.0 was an exact 0.30000000000000004.
    // DERIVED: the Double 0.1 is 3602879701896397/2^55; times 3 it lies halfway between two Doubles and rounds
    // to even, 0.30000000000000004, whose ULP is 2^-54, so its half ULP is 2^-55 = 2.7755575615628914E-17.
    (exactDouble(0.1) `doMultiply` exactDouble(3.0)).fuzz shouldBe Some(AbsoluteFuzz(math.ulp(0.30000000000000004) / 2, Box))
    (exactDouble(0.1) `doAdd` exactDouble(0.2)).fuzz shouldBe Some(AbsoluteFuzz(math.ulp(0.30000000000000004) / 2, Box))
    // DERIVED: 1E16 + 1 is not a Double; the sum rounds to 1E16, whose ULP is 2, so it stays fuzzy though whole.
    (exactDouble(1.0E16) `doAdd` exactDouble(1.0)).fuzz shouldBe Some(AbsoluteFuzz(1.0, Box))
  }
  it should "leave exact a product or sum that a Double holds exactly" in {
    // DERIVED: 0.5 x 3 = 3/2, 0.5 + 0.25 = 3/4 and 2 x 3 = 6 are all exact Doubles.
    (exactDouble(0.5) `doMultiply` exactDouble(3.0)).isExact shouldBe true
    (exactDouble(0.5) `doAdd` exactDouble(0.25)).isExact shouldBe true
    (FuzzyNumber(2) `doMultiply` FuzzyNumber(3)).isExact shouldBe true
  }

  behavior of "render double-precision noise (#900)"
  it should "mark noise with ≈ as the shortest decimal within four unit roundoffs" in {
    // DERIVED: 0.3 is within 4u x 0.3 = 1.3E-16 of 0.30000000000000004, which is 5.6E-17 away.
    (exactDouble(0.1) `doMultiply` exactDouble(3.0)).render shouldBe "0.3≈"
    (exactDouble(1.0E16) `doAdd` exactDouble(1.0)).render shouldBe "1.≈E+16"
    FuzzyNumber.pi.scale(PureNumber).render shouldBe "3.141592653589793≈"
  }
  it should "state the noise when strict, as the GUM asks" in {
    // DERIVED: half of 2^-54 is 2.78E-17, rounded up to two digits as 28 in places 18 and 19 (#203).
    (exactDouble(0.1) `doMultiply` exactDouble(3.0)).renderWith(true) shouldBe "0.300000000000000040[28]"
  }
  it should "leave a stated Gaussian and a coarse fuzz alone" in {
    FuzzyNumber("1836.15267343(11)").render shouldBe "1836.15267343(11)"
    // NOTE a written tolerance that an asterisk cannot state exactly is stated as written (#1109); it was "9.807*".
    FuzzyNumber("9.80665[35]").render shouldBe "9.80665[35]"
  }
  it should "parse ≈ as four unit roundoffs, and round-trip it" in {
    val parsed = FuzzyNumber("0.3≈")
    parsed.toNominalDouble shouldBe Some(0.3)
    // DERIVED: 4u x 0.3 = 4 x 2^-53 x 0.3 = 1.3322676295501878E-16
    parsed.fuzz shouldBe Some(AbsoluteFuzz(4 * math.pow(2, -53) * 0.3, Box))
    for (s <- Seq("0.3≈", "5.≈", "1.≈E+16", "-2.5≈", "3.141592653589793≈")) FuzzyNumber(s).render shouldBe s
  }

  behavior of "scale"
  it should "scale an absolute fuzz with the value between scalar representations (#892)" in {
    val angle = FuzzyNumber(Value.fromDouble(Some(1.0)), Radian, Some(AbsoluteFuzz(0.1, Gaussian)))
    // DERIVED: 0.1 pi = 0.3141592653589793; it was 0.1 until #892.
    angle.scale(PureNumber).fuzz shouldBe Some(AbsoluteFuzz(0.1 * math.Pi, Gaussian))
    // DERIVED: 0.1 / pi = 0.03183098861837907
    FuzzyNumber("3.14(10)").scale(Radian).fuzz.map(_.asInstanceOf[AbsoluteFuzz[Double]].magnitude).get shouldBe 0.1 / math.Pi +- 1E-15
    // DERIVED: 0.1 x 100 = 10
    FuzzyNumber("0.5(1)").scale(Percent).fuzz shouldBe Some(AbsoluteFuzz(10.0, Gaussian))
    // NOTE a relative fuzz has no units, so it is unchanged.
    val relative = FuzzyNumber(Value.fromDouble(Some(0.5)), PureNumber, Some(RelativeFuzz(0.01, Gaussian)))
    relative.scale(Percent).fuzz shouldBe Some(RelativeFuzz(0.01, Gaussian))
  }

  behavior of "cos"
  it should "work for 0" in {
    val target = FuzzyNumber(0, Radian)
    target.cos shouldBe FuzzyNumber(1, PureNumber)
  }
  it should "work for pi" in {
    val target = FuzzyNumber.pi
    target.cos shouldBe FuzzyNumber(-1, PureNumber)
  }
  it should "work for 2pi" in {
    // NOTE this involves evaluating sin of 2.5 pi
    val target = FuzzyNumber.twoPi
    target.cos shouldBe FuzzyNumber(1, PureNumber)
  }
  it should "work for pi/2" in {
    val target = FuzzyNumber.piBy2
    target.cos shouldBe FuzzyNumber(0, PureNumber)
  }
  it should "work for 3pi/2" in {
    val target = (FuzzyNumber.piBy2 `doMultiply` FuzzyNumber(3)).asNumber
    target.map(_.cos) shouldBe Some(FuzzyNumber(0, PureNumber))
  }
  it should "work for 3.141592653589793" in {
    val target = FuzzyNumber("3.1415926535897932384626433")
    val result = target.cos
    // NOTE: this is rather a low probability value (normally, we use 0.5)
    result.asInstanceOf[FuzzyNumber].fuzzyCompare(negate(FuzzyNumber.one), 0.1) shouldBe 0
  }
  it should "work for 3.141592653589793 backwards" in {
    val target = FuzzyNumber("3.1415926535897932384626433")
    val result = target.cos
    // NOTE: this is rather a low probability value (normally, we use 0.5)
    negate(FuzzyNumber.one).asInstanceOf[FuzzyNumber].fuzzyCompare(result, 0.1) shouldBe 0
  }

  behavior of "tan"
  it should "work for 0" in {
    val target = FuzzyNumber(0, Radian)
    target.tan shouldBe FuzzyNumber(0, PureNumber)
  }
  it should "work for pi" in {
    val target = FuzzyNumber.pi
    target.tan shouldBe FuzzyNumber(0, PureNumber)
  }
  it should "work for 2pi" in {
    val target = FuzzyNumber.twoPi
    target.tan shouldBe FuzzyNumber(0, PureNumber)
  }
  it should "work for pi/2" in {
    val target = FuzzyNumber.piBy2
    val actual = target.tan
    val expected = FuzzyNumber(Rational.infinity, PureNumber)
    actual shouldBe expected
  }
  it should "work for 3pi/2" in {
    val target = FuzzyNumber.piBy2 `doMultiply` FuzzyNumber(3)
    target.tan shouldBe FuzzyNumber(Rational.infinity.negate, PureNumber)
  }
  it should "work for 3.141592653589793" in {
    val target = FuzzyNumber("3.1415926535897932384626433")
    val result = target.tan
    // NOTE: this is rather a low probability value (normally, we use 0.5)
    // NOTE until #890 tan(pi) claimed a fuzz of 3.2E-31; it was pending from #889 to #890.
    result.asInstanceOf[FuzzyNumber].fuzzyCompare(FuzzyNumber.zero, 0.1) shouldBe 0
  }
  it should "work for 3.141592653589793 backwards (#199)" in {
    // NOTE #199 was an asymmetry: zero compared with tan(pi) disagreed with tan(pi) compared with
    // zero. It no longer reproduces: the two orders agree at every confidence below. The
    // pendingUntilFixed that stood here failed only on a pinned thresholdConfidence of
    // 0.09328109176797413, which is the figure the sin case above had before #706, not one that
    // says anything about the order of a comparison. No confidence is pinned now: the question
    // #199 asks is whether the order matters.
    val result = FuzzyNumber("3.1415926535897932384626433").tan.asInstanceOf[FuzzyNumber]
    val zero = FuzzyNumber.zero.asInstanceOf[FuzzyNumber]
    val confidences = Seq(0.5, 0.1, 0.05, 0.01)
    // NOTE the two orders agree, so #199's asymmetry is still gone. Since #897 tan(pi)'s threshold, like
    // sin(pi)'s above, is 0.339, so at 0.5 the two differ, each order saying so: (1, -1). Until #897 it was
    // 0.543, and every pair was (0, 0).
    confidences.map(p => (zero.fuzzyCompare(result, p), result.fuzzyCompare(zero, p))) shouldBe Seq((1, -1), (0, 0), (0, 0), (0, 0))
  }

  behavior of "exp"
  it should "work for non-exact 1" in {
    val x = FuzzyNumber("1.00000000000*", NatLog)
    x.normalize.render shouldBe "2.7182818285*" // #874: a Box is marked; was "2.718281828459[14]"
  }

  // Following are the tests of Ordering[Number]

  behavior of "compare"
  it should "work for 1, 1" in {
    val x = FuzzyNumber.one
    val y = FuzzyNumber.one
    summon[Numeric[FuzzyNumber]].compare(x, y) shouldBe 0
  }

  behavior of "same"

  import FuzzyNumber.*

  it should "think 1 and 1 are the same" in {
    val x = FuzzyNumber.one
    val y = FuzzyNumber.one
    summon[Fuzzy[FuzzyNumber]].same(0.95)(x, y) shouldBe true
  }
  it should "think pi and pi are the same" in {
    val x = FuzzyNumber.parse("3.142*").get
    val y = FuzzyNumber.pi
    // NOTE we check that these two numbers are the same with a confidence of 80%
    summon[Fuzzy[FuzzyNumber]].same(0.1)(x, y) shouldBe true
    // NOTE we check that these two numbers are not the same with a confidence of 90%
    summon[Fuzzy[FuzzyNumber]].same(0.9)(x, y) shouldBe false
  }

  behavior of "isProbablyZero"
  it should "think pi and pi are the same (1)" in {
    val x: FuzzyNumber = FuzzyNumber.parse("3.142").get
    val y: FuzzyNumber = FuzzyNumber.pi
    val zo: Option[FuzzyNumber] = (x `doAdd` negate(y)).asNumber
    zo.isDefined shouldBe true
    val z = zo.get
    z.isProbablyZero(0) shouldBe true
    z.isProbablyZero(1) shouldBe false
    z.isProbablyZero(0.05) shouldBe true
    z.isProbablyZero(0.895) shouldBe false
  }
  it should "think pi and pi are the same (2)" in {
    val x = FuzzyNumber.parse("3.1415927*").get
    val y = FuzzyNumber.pi
    val zo = (x `doSubtract` y).asNumber
    zo.isDefined shouldBe true
    val z = zo.get
    // NOTE (#886) was Some(1.0), right only by accident; and (#887) the threshold was 0.8921, a coverage.
    // DERIVED: the tail is 1 - 0.8921; the Box of "3.1415927*", 5E-8, is a Gaussian of sigma 2.887E-8,
    // and 3.1415927 - pi is 1.6077 sigma out. Wolfram: 1 - Erf[((3.1415927 - Pi)/(5*^-8/Sqrt[3]))/Sqrt[2]] = 0.10790
    z.thresholdConfidence.isDefined shouldBe true
    z.thresholdConfidence.get shouldBe 0.1079 +- 0.001
    z.isProbablyZero(0) shouldBe true // NOTE we won't have any confidence in this result
    z.isProbablyZero(1) shouldBe false // NOTE we wanted certainty and we don't get it!
    z.isProbablyZero(0.1) shouldBe true // NOTE this is just within the thresholdConfidence so it is true.
    z.isProbablyZero(0.875) shouldBe false // NOTE this is way outside the thresholdConfidence and so is false.
  }

  behavior of "make(Fuzziness)"
  it should "work" in {
    val fuzz = RelativeFuzz(1E-15, Box)
    // NOTE a match rather than asInstanceOf (#244), so a wrong type fails with its value.
    val n: FuzzyNumber = FuzzyNumber(Value.fromInt(1), PureNumber, None).addFuzz(fuzz) match {
      // NOTE since #330 every Number is a FuzzyNumber: what the type test meant is that it has a fuzz.
      case f if f.fuzz.isDefined => f
      case other => fail(s"addFuzz did not give a fuzzy number: $other")
    }
    val op = MonadicOperationExp
    val r: Option[Value] = Operations.doTransformValueMonadic(n.nominalValue)(op.functions)
    r.isDefined shouldBe true
    val q: FuzzyNumber = n.make(r.get, PureNumber)
    val xo = q.toNominalDouble
    xo.isDefined shouldBe true
    val x = xo.get
    val normalized: Field = q.make(Fuzziness.map[Double, Double, Double](1, x, relative = true, op.relativeFuzz, Some(fuzz))).normalize
    val z = normalized.asNumber
    val (_, w) = z.get.fuzz.get.getQualifiedString(x)
    w.substring(0, 17) + w.substring(18, 22) shouldBe "2.718281828459045[28]" // #203: was "2.718281828459045[27]"
  }
  it should "implement asComparedWith" in {
    val n: FuzzyNumber = FuzzyNumber(r"22/7")
    showPercentage(n.asComparedWith(FuzzyNumber.pi)) shouldBe "0.02%"
    showPercentage(FuzzyNumber.pi.asComparedWith(n)) shouldBe "0.02%"
  }

  behavior of "foucault"
  it should "do part of the calculation" in {
    val t = FuzzyNumber("16.5*")
    println(s"t fuzz: ${showFuzz(t)}")
    val square: Option[FuzzyNumber] = (t `doPower` 2).asNumber
    println(s"square fuzz: ${square.get.fuzz}")
    square.get.fuzz should matchPattern { case Some(RelativeFuzz(_, Box)) => }
    square.get.fuzz.get.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.006 +- 0.001
  }
  it should "calculate length of Foucault's pendulum but with relative box fuzziness" in {
    // NOTE this is here to support Foucault1.sc
    val g = FuzzyNumber("9.80665[35]")
    g.render shouldBe "9.80665[35]" // #1109: a written Box is stated where an asterisk cannot state it; #874 marked it "9.807*"
    val t = FuzzyNumber("16.5*")
    t.render shouldBe "16.5*"
    val tScaled: Option[FuzzyNumber] = (t `doDivide` twoPi).asNumber
    println(s"tScaled: ${tScaled.get}")
    tScaled.get.render shouldBe "2.626056561016273±0.3%"
    val square: Option[FuzzyNumber] = tScaled.flatMap(x => (x `doPower` 2).asNumber)
    println(s"square: ${square.get}")
    square.get.render shouldBe "6.896173061656615±0.61%"

    square.get.fuzz should matchPattern { case Some(RelativeFuzz(_, Box)) => }
    square.get.fuzz.get.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.006 +- 0.001
    val length: Option[FuzzyNumber] = square flatMap (x => (x `doMultiply` g).asNumber)

    // NOTE that the relative error bounds on length are the same as for square.
    // This is because the much small error (more precise value) of g does not reach the threshold of
    // a 0.5% change in the standard "wiggle" (at one standard deviation) of the square.
    length.get.render shouldBe "67.62835555509484±0.61%"
  }

  def showFuzz(x: FuzzyNumber, relative: Boolean = false): String =
    (for {
      z <- x.fuzz
      p <- x.toNominalDouble
      y <- z.normalize(p, relative)
      w = y.toString
    } yield w).getOrElse("invalid fuzz")

  it should "calculate length of Foucault's pendulum" in {
    // NOTE this is here to support Foucault2.sc
    val g = FuzzyNumber("9.81*")
    println(s"g fuzz: ${showFuzz(g)}")
    val t = FuzzyNumber("16.487(41)")
    println(s"t fuzz: ${showFuzz(t)}")

    val tScaled: Option[FuzzyNumber] = (t `doDivide` twoPi).asNumber
    println(s"tScaled fuzz: ${showFuzz(tScaled.get)}")
    val square: Option[FuzzyNumber] = tScaled.flatMap(x => (x `doPower` 2).asNumber)
    println(s"square fuzz: ${showFuzz(square.get)}")

    square.get.fuzz should matchPattern { case Some(RelativeFuzz(_, Gaussian)) => }
    square.get.fuzz.get.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.005 +- 0.0002

    val length: Option[FuzzyNumber] = square flatMap (x => (x `doMultiply` g).asNumber)
    println(s"length fuzz: ${showFuzz(length.get)}")
    length.get.fuzz shouldBe Some(RelativeFuzz(0.004973615575908292, Gaussian))
  }
  it should "calculate length of Foucault's pendulum 2" in {
    // NOTE this is here to support Foucault2.sc
    val g = FuzzyNumber("9.81*")
    println(s"g fuzz: ${showFuzz(g)}")
    val t = FuzzyNumber("16.5*")
    println(s"t fuzz: ${showFuzz(t)}")

    val tScaled: Option[FuzzyNumber] = (t `doDivide` twoPi).asNumber
    println(s"tScaled fuzz: ${showFuzz(tScaled.get)}")
    val square: Option[FuzzyNumber] = tScaled.flatMap(x => (x `doPower` 2).asNumber)
    println(s"square fuzz: ${showFuzz(square.get)}")

    square.get.fuzz should matchPattern { case Some(RelativeFuzz(_, Box)) => }
    square.get.fuzz.get.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.0060606 +- 0.000002

    val length: Option[FuzzyNumber] = square flatMap (x => (x `doMultiply` g).asNumber)
    println(s"length fuzz: ${showFuzz(length.get)}")
    // DERIVED (#971): the two Boxes, 0.1/16.5 and 0.005/9.81, add their half-widths: 0.00657029. g's
    // ratio to t's is 1 : 11.9, under the linear threshold of 200, so it is no longer dropped.
    length.get.fuzz shouldBe Some(RelativeFuzz(0.0065702900565285886, Trapezoid(0.08409785932721711)))
    println(s"length: ${length.get.render}")
  }
  it should "calculate length of Foucault's pendulum 3" in {
    // NOTE this should match the content of FoucaultSpec

    val g = FuzzyNumber(Value.fromDouble(Some(9.81)), PureNumber, Some(RelativeFuzz(1E-4, Box)))
    val t = FuzzyNumber(Value.fromDouble(Some(16.5)), PureNumber, Some(RelativeFuzz(0.01, Box)))

    println(s"g fuzz: ${showFuzz(g)}")
    println(s"t fuzz: ${showFuzz(t)}")

    val tScaled: Option[FuzzyNumber] = (t `doDivide` twoPi).asNumber
    println(s"tScaled fuzz: ${showFuzz(tScaled.get)}")
    val square: Option[FuzzyNumber] = tScaled.flatMap(x => (x `doPower` 2).asNumber)
    println(square)
    println(s"square fuzz (relative): ${showFuzz(square.get, true)}")
    println(s"square fuzz (absolute): ${showFuzz(square.get)}")

    square.get.fuzz should matchPattern { case Some(RelativeFuzz(_, Box)) => }
    //    square.get.fuzz.get.asInstanceOf[RelativeFuzz[Double]].tolerance shouldBe 0.0060606 +- 0.000002

    val length: Option[FuzzyNumber] = square flatMap (x => (x `doMultiply` g).asNumber)

    println(length.get.render)
    length.get.render shouldBe "67.65145773485139±2%"

    println(s"length fuzz: ${showFuzz(length.get)}")
    // DERIVED (#971): 0.02 + 1E-4, the two Box half-widths added, as a Trapezoid.
    length.get.fuzz shouldBe Some(RelativeFuzz(0.0201, Trapezoid(0.005)))
    println(s"length: ${length.get.render}")
  }
  // NOTE this was commented out because it was written as Expression arithmetic, which lives
  // above `core` (#610). It is the inverse of the three live Foucault tests above — they compute
  // the length from g and t, this computes g from the length and t — and it needs only the same
  // doDivide / doPower / doMultiply those use (#677).
  it should "calculate the acceleration due to gravity based on the London Foucault's pendulum" in {
    val l: FuzzyNumber = FuzzyNumber("22.45*")
    val t: FuzzyNumber = FuzzyNumber("9.5*")
    val ratio: Option[FuzzyNumber] = (twoPi `doDivide` t).asNumber
    val squared: Option[FuzzyNumber] = ratio.flatMap(x => (x `doPower` 2).asNumber)
    val g: Option[FuzzyNumber] = squared.flatMap(x => (l `doMultiply` x).asNumber)
    g.get.nominalValue shouldBe Left(Left(Some(9.820393077205809)))
    // NOTE this assertion was #679, and it was `pendingUntilFixed` from the release that found it
    // until the release that fixed it. t = 9.5 +- 0.05 is 0.526% relative; squaring doubles it; so
    // g carries about 1.05%, and the Expression route always agreed. This route used to give 0.95
    // -- too wide by t^2 = 90.25.
    //
    // The cause was that `Number("9.5*")` parsed to the Rational 19/2, whose inverse is the
    // Rational 2/19, so `GeneralNumber.transformMonadic` took its Rational branch, recomputed no
    // fuzziness, and carried AbsoluteFuzz(0.05) across untransformed: 5% of 9.5 became 5% of
    // 0.105. There is nothing left to dispatch on wrongly now that a fuzzy Number always carries
    // a Double (#682), so the Double branch runs and transforms the fuzz.
    // NOTE (#896) was 0.010526315789473684, 2r for r = 0.05 / 9.5 = 1/190. The inverse of a Box now covers its
    // wider side, 1/9.45: r + r^2, the first-order term r and the curvature term ½ 2 r^2 added, as a Box's are.
    // DERIVED: 2 (1/190 + 1/190^2) = 382/36100 = 0.010581717451523546
    // DERIVED (#971): l's Box, 0.005/22.45 = 2.22717E-4, is no longer dropped beside it (a ratio of
    // 47, under the linear threshold of 200), and Box half-widths add: 0.0108044346.
    g.get.fuzz.map(_.asInstanceOf[RelativeFuzz[Double]].tolerance).get shouldBe 382.0 / 36100 + 0.005 / 22.45 +- 1E-17
    g.get.fuzz.map(_.shape) should matchPattern { case Some(_: Trapezoid) => }
  }

  behavior of "scale from a root to a Scalar (#877)"
  it should "scale an exact square root to Radian" in {
    val target = within(5)(FuzzyNumber.scale(FuzzyNumber(Value.fromInt(3), SquareRoot, None), Radian))
    target.rep shouldBe Radian
    // Wolfram: N[Sqrt[3]/Pi, 16] = 0.5513288954217920
    target.toNominalDouble.get shouldBe 0.5513288954217920 +- 1E-15
  }
  it should "give NaN for an imaginary square root" in {
    // NOTE the NaN comes back labelled Radian, as any NaN scaled between Scalars does.
    within(5)(FuzzyNumber.scale(FuzzyNumber(Value.fromInt(-3), SquareRoot, None), Radian)).isValid shouldBe false
  }
  it should "compare an exact root with a fuzzy multiple of pi" in {
    val x = FuzzyNumber(Value.fromInt(3), SquareRoot, None)
    val y = FuzzyNumber(Value.fromDouble(Some(1.5)), Radian, Some(AbsoluteFuzz(0.01, Box)))
    // DERIVED: sqrt(3) = 1.732 < 1.5 pi = 4.712
    within(5)(FuzzyNumber.NumberIsOrdering.compare(x, y)) shouldBe -1
  }

  behavior of "Infinity (#878)"
  it should "be positive infinity on first use" in {
    within(5)(FuzzyNumber.Infinity).toNominalDouble shouldBe Some(Double.PositiveInfinity)
  }
  it should "be what an infinite Double specializes to" in {
    within(5)(FuzzyNumber(Double.PositiveInfinity)) shouldBe FuzzyNumber.Infinity
  }

  behavior of "compare a fuzzy number (#880)"
  it should "order NaN last, as an exact number does" in {
    // NOTE both used to throw, and agreed in that (#880); NaN now sorts last, as java.lang.Double.compare has it (#945).
    FuzzyNumber("2.5*").compare(FuzzyNumber.NaN) shouldBe -1
    FuzzyNumber(2.5).compare(FuzzyNumber.NaN) shouldBe -1
    FuzzyNumber(Rational(5, 2)).compare(FuzzyNumber.NaN) shouldBe -1
  }
  it should "order two Euler numbers by angle, as an exact number does" in {
    val x = FuzzyNumber(Value.fromRational(r"1/2"), Euler, Some(RelativeFuzz(0.001, Gaussian)))
    val y = FuzzyNumber(Value.fromRational(r"1/4"), Euler, None)
    // DERIVED: angle pi/2 > pi/4
    x.compare(y) shouldBe 1
    y.compare(x) shouldBe -1
  }

  behavior of "add fuzzy roots and logarithms (#879)"
  private val fuzzyRoot2 = FuzzyNumber(Value.fromInt(2), SquareRoot, Some(RelativeFuzz(0.001, Gaussian)))
  private val exactRoot1 = FuzzyNumber(Value.fromInt(1), SquareRoot, None)
  it should "add a fuzzy root to an exact one, not their radicands" in {
    val result = fuzzyRoot2 `doAdd` FuzzyNumber(Value.fromInt(2), SquareRoot, None)
    // Wolfram: N[2 Sqrt[2], 17] = 2.8284271247461901
    result.toNominalDouble.get shouldBe 2.8284271247461901 +- 1E-12
  }
  it should "give the same sum in either order" in {
    // Wolfram: N[Sqrt[2] + 1, 17] = 2.4142135623730950
    (fuzzyRoot2 `doAdd` exactRoot1).toNominalDouble.get shouldBe 2.4142135623730950 +- 1E-12
    (exactRoot1 `doAdd` fuzzyRoot2).toNominalDouble.get shouldBe 2.4142135623730950 +- 1E-12
  }
  it should "add a parsed fuzzy root" in {
    // Wolfram: N[2 Sqrt[2], 17] = 2.8284271247461901
    (FuzzyNumber("√2.000*") `doAdd` FuzzyNumber("√2")).toNominalDouble.get shouldBe 2.8284271247461901 +- 1E-3
  }
  it should "add a fuzzy NatLog number to an exact one, not their exponents" in {
    val fuzzyE = FuzzyNumber(Value.fromInt(1), NatLog, Some(RelativeFuzz(0.001, Gaussian)))
    val result = fuzzyE `doAdd` FuzzyNumber(Value.fromInt(1), NatLog, None)
    // Wolfram: N[2 E, 17] = 5.4365636569180905
    result.scale(PureNumber).toNominalDouble.get shouldBe 5.4365636569180905 +- 1E-12
  }

  behavior of "add Euler numbers (#883)"
  private def euler(r: Rational, f: Option[Fuzziness[Double]] = None) = FuzzyNumber(Value.fromRational(r), Euler, f)
  it should "add two exact Euler numbers whose sum is real" in {
    // DERIVED: Euler's identity, e∧iπ = -1 and e∧i0 = 1
    (euler(Rational.one) `doAdd` euler(Rational.one)) shouldBe FuzzyNumber(-2)
    (euler(Rational.zero) `doAdd` euler(Rational.zero)) shouldBe FuzzyNumber(2)
    (euler(Rational.two) `doAdd` euler(Rational.one)) shouldBe FuzzyNumber(0)
  }
  it should "add an exact real Euler number to a pure number" in {
    // DERIVED: e∧iπ + 1 = 0
    (euler(Rational.one) `doAdd` FuzzyNumber(1)) shouldBe FuzzyNumber(0)
    (FuzzyNumber(1) `doAdd` euler(Rational.one)) shouldBe FuzzyNumber(0)
  }
  it should "refuse a sum that is not real, naming both representations" in {
    val e = intercept[CoreException](euler(r"1/3") `doAdd` euler(r"1/3"))
    e.getMessage should include("Euler")
    e.getMessage should include("PureNumber")
  }

  behavior of "one sum and one product (#885)"
  private val fuzzyE = FuzzyNumber(Value.fromInt(1), NatLog, Some(RelativeFuzz(0.001, Gaussian)))
  it should "multiply a fuzzy root by pi, not divide it" in {
    // Wolfram: N[Sqrt[2] Pi, 17] = 4.4428829381583662
    (FuzzyNumber("√2.000*") `doMultiply` FuzzyNumber.pi).scale(PureNumber).toNominalDouble.get shouldBe 4.4428829381583662 +- 1E-12
    (FuzzyNumber.pi `doMultiply` FuzzyNumber("√2.000*")).scale(PureNumber).toNominalDouble.get shouldBe 4.4428829381583662 +- 1E-12
  }
  it should "multiply a fuzzy NatLog number by multiplying the quantities, not the exponents" in {
    // Wolfram: N[E^2, 17] = 7.3890560989306502
    (fuzzyE `doMultiply` fuzzyE).scale(PureNumber).toNominalDouble.get shouldBe 7.3890560989306502 +- 1E-12
    (fuzzyE `doMultiply` FuzzyNumber.e).scale(PureNumber).toNominalDouble.get shouldBe 7.3890560989306502 +- 1E-12
    // Wolfram: N[E Pi, 17] = 8.5397342226735671
    (FuzzyNumber.pi `doMultiply` fuzzyE).scale(PureNumber).toNominalDouble.get shouldBe 8.5397342226735671 +- 1E-12
  }
  it should "scale the fuzz of a fuzzy first operand" in {
    // DERIVED: 2 x (2.5 ± 0.05) = 5.0 ± 0.1, the same relative fuzz, whichever operand comes first
    FuzzyNumber("2.5*").doMultiple(2).fuzz shouldBe Some(RelativeFuzz(0.02, Box))
    FuzzyNumber.two.doMultiply(FuzzyNumber("2.5*")).fuzz shouldBe Some(RelativeFuzz(0.02, Box))
  }
  it should "keep a fuzzy angle an angle when multiplied by a pure number" in {
    val theta = FuzzyNumber(Value.fromDouble(Some(0.25)), Radian, Some(AbsoluteFuzz(0.01, Box)))
    (theta `doMultiply` FuzzyNumber.two).rep shouldBe Radian
  }
  it should "return a fuzzy number unchanged when adding exact zero or multiplying by exact one" in {
    // DERIVED: x + 0 = x and x × 1 = x exactly, whatever the representation or fuzz of x
    val x = FuzzyNumber("√2.000*")
    (x `doAdd` FuzzyNumber.zero) shouldBe x
    (x `doMultiply` FuzzyNumber.one) shouldBe x
    (fuzzyE `doAdd` FuzzyNumber.zero) shouldBe fuzzyE
  }
  it should "give exact zero for a fuzzy number times exact zero" in {
    // DERIVED: x × 0 = 0 exactly
    (FuzzyNumber("2.5*") `doMultiply` FuzzyNumber.zero) shouldBe FuzzyNumber.zero
  }

  behavior of "parse (#921)"
  it should "fail, not throw, for mismatched fuzz brackets" in {
    FuzzyNumber.parse("1.23(4]").isFailure shouldBe true
  }
  it should "fail, not throw, for an exponent beyond Int" in {
    FuzzyNumber.parse("1.5E99999999999").isFailure shouldBe true
  }

  behavior of "power with a fuzzy exponent near zero (#958)"

  private def boxed(x: Double): FuzzyNumber = FuzzyNumber(Value.fromDouble(Some(x)), PureNumber, Some(AbsoluteFuzz(0.01, Box)))

  it should "propagate an exponent's fuzz in absolute terms where its value is zero" in {
    // Wolfram: 2^Around[0, 0.01] is Around[1., 0.006931471805599453] and 3^Around[0, 0.01] is
    // Around[1., 0.010986122886681098]: d(x^y)/dy = x^y ln x, which at y = 0 is ln x.
    val two = FuzzyNumber(2).power(boxed(0.0))
    two.toNominalDouble shouldBe Some(1.0)
    two.fuzz should matchPattern { case Some(AbsoluteFuzz(m: Double, _)) if math.abs(m - 0.006931471805599453) < 1E-12 => }
    val three = FuzzyNumber(3).power(boxed(0.0))
    three.fuzz should matchPattern { case Some(AbsoluteFuzz(m: Double, _)) if math.abs(m - 0.010986122886681098) < 1E-12 => }
  }

  it should "give NaN for a zero base whose exponent's fuzz spans zero" in {
    // Wolfram: 0^Around[0, 0.01] and Around[0, 0.01]^Around[0, 0.01] are both Indeterminate.
    FuzzyNumber(0).power(boxed(0.0)) shouldBe FuzzyNumber.NaN
    boxed(0.0).power(boxed(0.0)) shouldBe FuzzyNumber.NaN
  }

  it should "leave the cases that were right alone" in {
    // NOTE Wolfram gives Indeterminate for 0^0 and Around[0, 0.01]^0; this library follows IEEE 754
    // pow, for which x^0 is 1 for every x. Wolfram gives Around[0., Indeterminate] for
    // 0^Around[0.5, 0.01], but 0^y is exactly 0 throughout [0.49, 0.51].
    boxed(0.0).power(FuzzyNumber(0)) shouldBe FuzzyNumber.one
    FuzzyNumber(0).power(FuzzyNumber(0)) shouldBe FuzzyNumber.one
    FuzzyNumber(0).power(boxed(0.5)).toNominalDouble shouldBe Some(0.0)
  }

  behavior of "negating an Euler number (#938)"

  it should "turn it half a circle" in {
    // DERIVED: -e^(iπx) = e^(iπ(x+1)), modulated into (-1, 1]: -i = e^(-iπ/2), -(-1) = 1 = e^0, -1 = e^(iπ).
    def euler(r: Rational) = FuzzyNumber(Value.fromRational(r), Euler, None)
    negate(euler(Rational.half)) shouldBe euler(Rational.half.negate)
    negate(euler(Rational.one)) shouldBe euler(Rational.zero)
    negate(euler(Rational.zero)) shouldBe euler(Rational.one)
    (-euler(Rational.half)) shouldBe RealField(euler(Rational.half.negate))
  }

  it should "keep a fuzzy Euler number's fuzz" in {
    val x = FuzzyNumber(Value.fromDouble(Some(0.25)), Euler, Some(AbsoluteFuzz(0.01, Box)))
    val y = negate(x)
    y.rep shouldBe Euler
    y.toNominalDouble.get shouldBe -0.75 +- 1E-12
    y.fuzz.isDefined shouldBe true
  }
}
