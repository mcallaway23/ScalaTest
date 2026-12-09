//> using test.dep "org.scalameta::munit::1.0.0"
import Problem1.*
class Problem1Suite extends munit.FunSuite {
  test("base best group price test") {
    var rates = Seq(
        Rate("M1", "Military"), 
        Rate("M2", "Military"), 
        Rate("S1", "Senior"), 
        Rate("S2", "Senior"))

    var cabinPrices = Seq(
        CabinPrice("CA", "M1", 200.00),
        CabinPrice("CA", "M2", 250.00),
        CabinPrice("CA", "S1", 225.00),
        CabinPrice("CA", "S2", 260.00),
        CabinPrice("CB", "M1", 230.00),
        CabinPrice("CB", "M2", 260.00),
        CabinPrice("CB", "S1", 245.00),
        CabinPrice("CB", "S2", 270.00)
    )
    val actual: Seq[BestGroupPrice] = getBestGroupPrices(rates, cabinPrices)
    val expected = Seq(
        BestGroupPrice("CA", "M1", 200.00, "Military"),
        BestGroupPrice("CA", "S1", 225.00, "Senior"),
        BestGroupPrice("CB", "M1", 230.00, "Military"),
        BestGroupPrice("CB", "S1", 245.00, "Senior")
    )
    assertEquals(actual, expected)
  }

  test("making sure M2 or S2 can be chosen") {
    var rates = Seq(
        Rate("M1", "Military"), 
        Rate("M2", "Military"), 
        Rate("S1", "Senior"), 
        Rate("S2", "Senior"))

    var cabinPrices = Seq(
        CabinPrice("CA", "M1", 200.00),
        CabinPrice("CA", "M2", 190.00),
        CabinPrice("CA", "S1", 225.00),
        CabinPrice("CA", "S2", 180.00),
        CabinPrice("CB", "M1", 230.00),
        CabinPrice("CB", "M2", 260.00),
        CabinPrice("CB", "S1", 245.00),
        CabinPrice("CB", "S2", 270.00)
    )
    val actual: Seq[BestGroupPrice] = getBestGroupPrices(rates, cabinPrices)
    val expected = Seq(
        BestGroupPrice("CA", "M2", 190.00, "Military"),
        BestGroupPrice("CA", "S2", 180.00, "Senior"),
        BestGroupPrice("CB", "M1", 230.00, "Military"),
        BestGroupPrice("CB", "S1", 245.00, "Senior")
    )
    assertEquals(actual, expected)
  }

  test("rates with no cabins for them") {
    var rates = Seq(
        Rate("M1", "Military"), 
        Rate("M2", "Military"), 
        Rate("S1", "Senior"), 
        Rate("S2", "Senior"))

    var cabinPrices = Seq(
        CabinPrice("CA", "M1", 200.00),
        CabinPrice("CA", "S1", 225.00),
        CabinPrice("CB", "M1", 230.00),
        CabinPrice("CB", "S1", 245.00)
    )
    val actual: Seq[BestGroupPrice] = getBestGroupPrices(rates, cabinPrices)
    val expected = Seq(
        BestGroupPrice("CA", "M1", 200.00, "Military"),
        BestGroupPrice("CA", "S1", 225.00, "Senior"),
        BestGroupPrice("CB", "M1", 230.00, "Military"),
        BestGroupPrice("CB", "S1", 245.00, "Senior")
    )
    assertEquals(actual, expected)
  }

  test("cabins with no rates for them") {
    var rates = Seq(
        Rate("M1", "Military"), 
        Rate("M2", "Military"), 
        Rate("S1", "Senior"), 
        Rate("S2", "Senior"))

    var cabinPrices = Seq(
        CabinPrice("CA", "M1", 200.00),
        CabinPrice("CA", "M2", 250.00),
        CabinPrice("CA", "S1", 225.00),
        CabinPrice("CA", "S2", 260.00),
        CabinPrice("CB", "M1", 230.00),
        CabinPrice("CB", "D2", 260.00),
        CabinPrice("CB", "S1", 245.00),
        CabinPrice("CB", "S2", 270.00),
        CabinPrice("CC", "S3", 245.00),
        CabinPrice("CC", "M3", 270.00)
    )
    val actual: Seq[BestGroupPrice] = getBestGroupPrices(rates, cabinPrices)
    val expected = Seq(
        BestGroupPrice("CA", "M1", 200.00, "Military"),
        BestGroupPrice("CA", "S1", 225.00, "Senior"),
        BestGroupPrice("CB", "M1", 230.00, "Military"),
        BestGroupPrice("CB", "S1", 245.00, "Senior")
    )
    assertEquals(actual, expected)
  }

}