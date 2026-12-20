## ----test-setup---------------------------------------------------------------
library(cifmodeling)
data(diabetes.complications)

## ----test-gray----------------------------------------------------------------
fit_gray <- ciftest(
  Event(t, epsilon) ~ fruitq1,
  data = diabetes.complications,
  outcome.type = "competing-risk",
  test = "gray"
)
fit_gray
generics::tidy(fit_gray)

## ----test-augmented-----------------------------------------------------------
fit_aug <- ciftest(
  Event(t, epsilon) ~ fruitq1,
  data = diabetes.complications,
  outcome.type = "competing-risk",
  test = "augmented"
)
fit_aug
generics::tidy(fit_aug)

## ----test-temporal-directions-------------------------------------------------
fit_early <- ciftest(
  Event(t, epsilon) ~ fruitq1,
  data = diabetes.complications,
  outcome.type = "competing-risk",
  test = "early"
)
fit_late <- ciftest(
  Event(t, epsilon) ~ fruitq1,
  data = diabetes.complications,
  outcome.type = "competing-risk",
  test = "late"
)
fit_early
fit_late

## ----test-multiple------------------------------------------------------------
fit_ditzhaus <- ciftest(
  Event(t, epsilon) ~ fruitq1,
  data = diabetes.complications,
  outcome.type = "competing-risk",
  test = "ditzhaus"
)
fit_ditzhaus
generics::tidy(fit_ditzhaus)
fit_ditzhaus$directions

## ----test-custom-multiple-----------------------------------------------------
fit_custom <- ciftest(
  Event(t, epsilon) ~ fruitq1,
  data = diabetes.complications,
  outcome.type = "competing-risk",
  component.test = "augmented",
  directions = rbind(
    early = c(rho = 1, gamma = 0),
    late  = c(rho = 0, gamma = 1)
  )
)
fit_custom

## ----test-maxcombo------------------------------------------------------------
fit_maxcombo <- ciftest(
  Event(t, epsilon) ~ fruitq1,
  data = diabetes.complications,
  outcome.type = "competing-risk",
  test = "maxcombo",
  code.exposure.ref = 0
)
fit_maxcombo

## ----test-maxcombo-one-sided--------------------------------------------------
ciftest(
  Event(t, epsilon) ~ fruitq1,
  data = diabetes.complications,
  outcome.type = "competing-risk",
  test = "maxcombo",
  alternative = "less",
  code.exposure.ref = 0
)

