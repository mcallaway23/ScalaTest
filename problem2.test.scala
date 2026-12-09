//> using test.dep "org.scalameta::munit::1.0.0"
import Problem2.*
class Problem2Suite extends munit.FunSuite {
    test("dontCombine returns true, cant combine") {
        var promotions = Seq(
                Promotion("P1", Seq("P3")), 
                Promotion("P2", Seq("P4", "P5")), 
                Promotion("P3", Seq("P1")), 
                Promotion("P4", Seq("P2")),
                Promotion("P5", Seq("P2")))
        var combination = Seq(
            "P1", "P3", "P4"
        )
        val actual: Boolean = dontCombine(combination, promotions)
        val expected: Boolean = true;
        assertEquals(actual, expected)
    }
    test("dontCombine returns false, can combine") {
        var promotions = Seq(
                Promotion("P1", Seq("P3")), 
                Promotion("P2", Seq("P4", "P5")), 
                Promotion("P3", Seq("P1")), 
                Promotion("P4", Seq("P2")),
                Promotion("P5", Seq("P2")))
        var combination = Seq(
            "P1", "P4", "P5"
        )
        val actual: Boolean = dontCombine(combination, promotions)
        val expected: Boolean = false;
        assertEquals(actual, expected)
    }

    test("base All Combinable Promotions Case") {
        var promotions = Seq(
                Promotion("P1", Seq("P3")), 
                Promotion("P2", Seq("P4", "P5")), 
                Promotion("P3", Seq("P1")), 
                Promotion("P4", Seq("P2")),
                Promotion("P5", Seq("P2")))
        val actual: Seq[PromotionCombo] = allCombinablePromotions(promotions)
        val expected = Seq(
            PromotionCombo(promotionCodes = Seq("P1", "P2")),
            PromotionCombo(promotionCodes = Seq("P2", "P3")),
            PromotionCombo(promotionCodes = Seq("P1", "P4", "P5")),
            PromotionCombo(promotionCodes = Seq("P3", "P4", "P5"))
        )
        assertEquals(actual, expected)
    }

    test("All promotions are not combinable") {
        var promotions = Seq(
                Promotion("P1", Seq("P2","P3","P4","P5")), 
                Promotion("P2", Seq("P1","P3","P4","P5")), 
                Promotion("P3", Seq("P1","P2","P4","P5")), 
                Promotion("P4", Seq("P1","P2","P3","P5")),
                Promotion("P5", Seq("P1","P2","P3","P4")))
        val actual: Seq[PromotionCombo] = allCombinablePromotions(promotions)
        val expected = Seq(
            PromotionCombo(promotionCodes = Seq("P1")),
            PromotionCombo(promotionCodes = Seq("P2")),
            PromotionCombo(promotionCodes = Seq("P3")),
            PromotionCombo(promotionCodes = Seq("P4")),
            PromotionCombo(promotionCodes = Seq("P5"))
        )
        assertEquals(actual, expected)
    }

    test("All promotions are combinable") {
        var promotions = Seq(
                Promotion("P1", Seq.empty), 
                Promotion("P2", Seq.empty), 
                Promotion("P3", Seq.empty), 
                Promotion("P4", Seq.empty),
                Promotion("P5", Seq.empty))
        val actual: Seq[PromotionCombo] = allCombinablePromotions(promotions)
        val expected = Seq(
            PromotionCombo(promotionCodes = Seq("P1","P2", "P3", "P4", "P5"))
        )
        assertEquals(actual, expected)
    }

    test("Lots of promotions") {
        var promotions = Seq(
                Promotion("P1", Seq("P3", "P7")), 
                Promotion("P2", Seq("P4", "P5", "P8")), 
                Promotion("P3", Seq("P1", "P6")), 
                Promotion("P4", Seq("P2", "P9")),
                Promotion("P5", Seq("P2", "P9")),
                Promotion("P6", Seq("P3")), 
                Promotion("P7", Seq("P1", "P8")), 
                Promotion("P8", Seq("P2", "P7")), 
                Promotion("P9", Seq("P4", "P5", "P10")),
                Promotion("P10", Seq("P9")))
        val actual: Seq[PromotionCombo] = allCombinablePromotions(promotions)

        val expected = Seq(
            PromotionCombo(promotionCodes = Seq("P3", "P8", "P9")),
            PromotionCombo(promotionCodes = Seq("P1", "P2", "P6", "P9")),
            PromotionCombo(promotionCodes = Seq("P1", "P2", "P6", "P10")),
            PromotionCombo(promotionCodes = Seq("P1", "P6", "P8", "P9")),
            PromotionCombo(promotionCodes = Seq("P2", "P3", "P7", "P9")),
            PromotionCombo(promotionCodes = Seq("P2", "P3", "P7", "P10")),
            PromotionCombo(promotionCodes = Seq("P2", "P6", "P7", "P9")),
            PromotionCombo(promotionCodes = Seq("P2", "P6", "P7", "P10")),
            PromotionCombo(promotionCodes = Seq("P3", "P4", "P5", "P7", "P10")),
            PromotionCombo(promotionCodes = Seq("P3", "P4", "P5", "P8", "P10")),
            PromotionCombo(promotionCodes = Seq("P4", "P5", "P6", "P7", "P10")),
            PromotionCombo(promotionCodes = Seq("P1", "P4", "P5", "P6", "P8", "P10"))
        )
        assertEquals(actual, expected)
    }

    test("Few promotions") {
        var promotions = Seq(
                Promotion("P1", Seq.empty))
        val actual: Seq[PromotionCombo] = allCombinablePromotions(promotions)
        val expected = Seq(
            PromotionCombo(promotionCodes = Seq("P1"))
        )
        assertEquals(actual, expected)
    }

    test("base Promotion Combo P1") {
        var promotions = Seq(
                Promotion("P1", Seq("P3")), 
                Promotion("P2", Seq("P4", "P5")), 
                Promotion("P3", Seq("P1")), 
                Promotion("P4", Seq("P2")),
                Promotion("P5", Seq("P2")))
        val actual: Seq[PromotionCombo] = combinablePromotions("P1", promotions)
        val expected = Seq(
            PromotionCombo(promotionCodes = Seq("P1", "P2")),
            PromotionCombo(promotionCodes = Seq("P1", "P4", "P5"))
        )
        assertEquals(actual, expected)
    }

    test("base Promotion Combo P3") {
        var promotions = Seq(
                Promotion("P1", Seq("P3")), 
                Promotion("P2", Seq("P4", "P5")), 
                Promotion("P3", Seq("P1")), 
                Promotion("P4", Seq("P2")),
                Promotion("P5", Seq("P2")))
        val actual: Seq[PromotionCombo] = combinablePromotions("P3", promotions)
        val expected = Seq(
            PromotionCombo(promotionCodes = Seq("P2", "P3")),
            PromotionCombo(promotionCodes = Seq("P3", "P4", "P5"))
        )
        assertEquals(actual, expected)
    }

    test("All promotions are combinable P1") {
        var promotions = Seq(
                Promotion("P1", Seq.empty), 
                Promotion("P2", Seq.empty), 
                Promotion("P3", Seq.empty), 
                Promotion("P4", Seq.empty),
                Promotion("P5", Seq.empty))
        val actual: Seq[PromotionCombo] = combinablePromotions("P1", promotions)
        val expected = Seq(
            PromotionCombo(promotionCodes = Seq("P1","P2", "P3", "P4", "P5"))
        )
        assertEquals(actual, expected)
    }

    test("No promotions are combinable with P2") {
       var promotions = Seq(
                Promotion("P1", Seq("P2", "P3")), 
                Promotion("P2", Seq("P1", "P3", "P4", "P5")), 
                Promotion("P3", Seq("P1", "P2")), 
                Promotion("P4", Seq("P2")),
                Promotion("P5", Seq("P2")))
        val actual: Seq[PromotionCombo] = combinablePromotions("P2", promotions)
        val expected = Seq(
            PromotionCombo(promotionCodes = Seq("P2"))
        )
        assertEquals(actual, expected)
    }
}