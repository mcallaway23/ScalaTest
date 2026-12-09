object Problem2 {
    case class Promotion(code: String, notCombinableWith: Seq[String])
    case class PromotionCombo(promotionCodes: Seq[String])

    def allCombinablePromotions(allPromotions: Seq[Promotion]): Seq[PromotionCombo] = {
        getAllCombinablePromotionsForPromoCodeList(allPromotions)
    }

    // gets all combinable promotions and then filters by those that contain the selected promo code
    def combinablePromotions(promotionCode: String, allPromotions: Seq[Promotion]): Seq[PromotionCombo] = {
        val promoCodeCombos = getAllCombinablePromotionsForPromoCodeList(allPromotions).filter(combo => combo.promotionCodes.contains(promotionCode))
        promoCodeCombos
    }   

    def getAllCombinablePromotionsForPromoCodeList(allPromotions: Seq[Promotion]): Seq[PromotionCombo] = {
        // get a list of all base promotions i.e. "P1", "P2", "P3", "P4", "P5"
        val AllPromotionCodes: Seq[String] = allPromotions.map(_.code).distinct
        
        // get all possible combinations of these base promotions
        // pass them through dontCombine checking if the combination
        // has codes that can't be combined, if it does then it's not added to the list of combinations
        val combinations = (1 to AllPromotionCodes.length)
            .flatMap(AllPromotionCodes.combinations)
            .filterNot(combo => dontCombine(combo, allPromotions))
            .toList
        
        // remove all combinations that are subsets of other valid combinations
        val filteredCombinations: Seq[PromotionCombo] = combinations.filterNot(combo => 
            combinations.exists(otherSet => otherSet.size > combo.size && combo.diff(otherSet).isEmpty))
            .map(combo => PromotionCombo(combo))
        filteredCombinations
    }

    // takes a particular combination and makes sure that this combination doesn't
    // include both a promotion code, and one of the codes the promotion code is not combinable with
    def dontCombine(combination: Seq[String], allPromotions: Seq[Promotion]): Boolean = {
        allPromotions.exists(promotionCode => {
            combination.contains(promotionCode.code) && promotionCode.notCombinableWith.exists(combination.contains)
        })
    }
}