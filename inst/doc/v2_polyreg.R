## ----setup-polyreg, include=FALSE---------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
if (!requireNamespace("cifmodeling", quietly = TRUE)) {
  stop("Package 'cifmodeling' is not available during vignette build.")
}
library(cifmodeling)
data("diabetes.complications", package = "cifmodeling")

## ----polyreg-data-------------------------------------------------------------
analysis_data <- diabetes.complications
analysis_data$low_fruit <- as.integer(analysis_data$fruitq == "Q1")

## ----polyreg-unadjusted, warning=FALSE, message=FALSE-------------------------
fit_unadjusted <- polyreg(
  nuisance.model = Event(t, epsilon) ~ 1,
  exposure = "low_fruit",
  data = analysis_data,
  code.exposure.ref = 0,
  outcome.type = "competing-risk",
  time.point = 8,
  effect.measure1 = "RR",
  effect.measure2 = "RR"
)
summary(fit_unadjusted)

## ----polyreg-adjusted, eval=FALSE---------------------------------------------
# fit_adjusted <- polyreg(
#   nuisance.model = Event(t, epsilon) ~ age + sex,
#   exposure = "low_fruit",
#   data = analysis_data,
#   code.exposure.ref = 0,
#   outcome.type = "competing-risk",
#   time.point = 8,
#   effect.measure1 = "RR",
#   effect.measure2 = "RR"
# )
# summary(fit_adjusted)

## ----polyreg-mixed, eval=FALSE------------------------------------------------
# fit_mixed <- polyreg(
#   nuisance.model = Event(t, epsilon) ~ age + sex,
#   exposure = "low_fruit",
#   data = analysis_data,
#   code.exposure.ref = 0,
#   outcome.type = "competing-risk",
#   time.point = 8,
#   effect.measure1 = "RR",
#   effect.measure2 = "SHR"
# )
# summary(fit_mixed)

## ----polyreg-accessors--------------------------------------------------------
coef(fit_unadjusted)
vcov(fit_unadjusted)
nobs(fit_unadjusted)

