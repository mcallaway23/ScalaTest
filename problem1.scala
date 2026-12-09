object Problem1 {
  case class Rate(rateCode: String, rateGroup: String)

  case class CabinPrice(cabinCode: String, rateCode: String, price: BigDecimal)

  case class BestGroupPrice(cabinCode: String, rateCode: String, price: BigDecimal, rateGroup: String)

  def getBestGroupPrices(rates: Seq[Rate], prices: Seq[CabinPrice]): Seq[BestGroupPrice] = {
    // map rates for easier lookup
    val ratesMap: Map[String, String] = rates.map(f => (f.rateCode, f.rateGroup)).toMap
    // create a list of BestGroupPrice objects that holds every possible group price
    // doing this because cabin rate does not have a rateGroup which is the real binding
    // field here so making a list of all group prices including rate group
    val ratesByRateGroup: Seq[BestGroupPrice] = prices.flatMap {
      case CabinPrice(cabinCode: String, rateCode: String, price: BigDecimal) =>
        ratesMap.get(rateCode.toString()).map { rateGroup => 
          BestGroupPrice(cabinCode, rateCode, price, rateGroup) 
        }
    }
      
    // sort group prices by cabin code, then rate group, then price to find the lowest price for each
    val sortedRates = ratesByRateGroup.sortBy(f => (f.cabinCode, f.rateGroup, f.price))
    var bestGroupPrice: Seq[BestGroupPrice] = Seq.empty
    //go down the list and add the first of a given cabin code, rate group, and price to the list since it's the lowest
    sortedRates.foreach { sortedRate => 
      val exists = bestGroupPrice.exists(groupPrice => groupPrice.cabinCode == sortedRate.cabinCode && groupPrice.rateGroup == sortedRate.rateGroup) 
      if(!exists) {
        bestGroupPrice = bestGroupPrice :+ sortedRate
      }  
      
    }
    bestGroupPrice
  }

}