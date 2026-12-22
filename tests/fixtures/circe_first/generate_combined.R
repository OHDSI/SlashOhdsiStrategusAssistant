# Fixed synthetic construction; no model-authored R. See manifest.json.
drug <- Capr::cs(300001L, name = "Synthetic drug")
condition <- Capr::cs(300002L, name = "Synthetic condition")
lookback <- Capr::duringInterval(
  startWindow = Capr::eventStarts(-Inf, -1, index = "startDate"),
  endWindow = Capr::eventEnds(-180, Inf, index = "startDate"),
  ignoreObservationPeriod = TRUE
)
support <- Capr::duringInterval(startWindow = Capr::eventStarts(-365, 0, index = "startDate"))
cohort <- Capr::cohort(
  entry = Capr::entry(
    Capr::drugExposure(drug, Capr::age(Capr::gte(18L)), Capr::nestedWithAll(
      Capr::exactly(0L, Capr::drugExposure(drug), aperture = lookback),
      Capr::atLeast(1L, Capr::conditionOccurrence(condition), aperture = support)
    )),
    observationWindow = Capr::continuousObservation(365L, 0L),
    primaryCriteriaLimit = "First"
  ),
  attrition = Capr::attrition(expressionLimit = "First"),
  exit = Capr::exit(endStrategy = Capr::fixedExit(index = "startDate", offsetDays = 30L)),
  era = Capr::era(eraDays = 0L)
)
Capr::writeCohort(cohort, "drug_condition_age.json")
