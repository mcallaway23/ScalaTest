object Problem2v2 {
    case class Promotion(code: String, notCombinableWith: Seq[String])
    case class PromotionWithCombo(code: String, combinableWith: Seq[String])
    case class PromotionCombo(promotionCodes: Seq[String])

    def allCombinablePromotions(allPromotions: Seq[Promotion]): Seq[PromotionCombo] = {
        val combos = getPromotionCombo(Seq.empty, getAllPromotionCodesMap(allPromotions), getAllCompatiblePromotionsMap(getCombinablePromotionList(allPromotions)))
        combos.filterNot(combo => 
            // if this is a subset of a larger combo, then filter it out
            combos.exists(otherSet => otherSet.size > combo.size && combo.diff(otherSet).isEmpty))
            .map(combo => PromotionCombo(combo))
    }

    // get map of all possible promotions as a seq of strings
    private def getAllPromotionCodesMap(allPromotions: Seq[Promotion]) : Seq[String] = {
        allPromotions.map(_.code).distinct
    }

    // create a map of promotion codes mapped to the list of promotions they are combinable with
    private def getAllCompatiblePromotionsMap(allCombinablePromotions: Seq[PromotionWithCombo]): Map[String, Set[String]] = {
        allCombinablePromotions.map(f => f.code -> f.combinableWith.toSet).toMap
    }

    def combinablePromotions(promotionCode: String, allPromotions: Seq[Promotion]): Seq[PromotionCombo] = {
        // get our list of promotions with the promotions they can be a part of
        val compatibleMap: Map[String, Set[String]] = getAllCompatiblePromotionsMap(getCombinablePromotionList(allPromotions))
        // now only create the subsets that involve the promotionCode that we've passed in
        // so we start with promotion code and then pass in leftToCombine as all the compatible promotions with that promotion code
        val combos = getPromotionCombo(Seq(promotionCode), compatibleMap(promotionCode).toSeq, compatibleMap)
        combos.map(combo => PromotionCombo(combo))
        combos.filterNot(combo => 
            combos.exists(otherSet => otherSet.size > combo.size && combo.diff(otherSet).isEmpty))
            .map(combo => PromotionCombo(combo))
    }   

    // instead of looking at what each promotion can't be a part of, flip it to look at what each promotion can be a part of in combo
    private def getCombinablePromotionList(allPromotions: Seq[Promotion]): Seq[PromotionWithCombo] = {
        val compatiblePromotions: Seq[PromotionWithCombo] = allPromotions.map { item => 
            val compatible = getAllPromotionCodesMap(allPromotions).filterNot(item.notCombinableWith.contains)
            val compatibleWithExclusion = compatible.filterNot(_ == item.code)
            PromotionWithCombo(item.code, combinableWith = compatibleWithExclusion)
        }
        compatiblePromotions
    }

    private def getPromotionCombo(currentCombo: Seq[String], leftToCombine: Seq[String], compatibleList: Map[String, Set[String]]): Seq[Seq[String]] = {
        // nothing left to look at return combo
        if (leftToCombine.isEmpty) {
            if (currentCombo.size > 1) Seq(currentCombo) else Seq.empty
        } else {
            // look at the next item in the list of possible combinations left
            // then filter leftToCombine, by what this next code is allowed to combine with
            leftToCombine.indices.flatMap { i => 
                val nextCode = leftToCombine(i)
                val leftAfterNextCode = leftToCombine.drop(i + 1).filter(compatibleList(nextCode).contains)
                getPromotionCombo(currentCombo :+ nextCode, leftAfterNextCode, compatibleList)    
            }
        }
    }


}