## ----setup01, include=FALSE---------------------------------------------------
knitr::opts_chunk$set(
  collapse   = TRUE,
  comment    = "#>",
  fig.path   = "fig/overview-",
  fig.ext    = "png",
  fig.width  = 6,
  fig.height = 4,
  dpi        = 300,
  fig.retina = 2,
  fig.align  = "center",
  out.width  = "70%"
)
if (!requireNamespace("cifmodeling", quietly = TRUE)) {
  stop("Package 'cifmodeling' is not available during vignette build.")
}
library(cifmodeling)
data("diabetes.complications", package = "cifmodeling")
set.seed(1)

## ----overview-cif, fig.cap="Cumulative incidence of diabetic retinopathy in two fruit-intake groups", warning=FALSE, message=FALSE----
fit_cif <- cifcurve(
  Event(t, epsilon) ~ fruitq1,
  data = diabetes.complications,
  outcome.type = "competing-risk",
  code.event1 = 1
)

cifplot(
  fit_cif,
  type.y = "risk",
  label.x = "Years from registration",
  label.y = "Cumulative incidence of retinopathy",
  add.risktable = FALSE
)

## ----overview-gray, warning=FALSE, message=FALSE------------------------------
ciftest(
  Event(t, epsilon) ~ fruitq1,
  data = diabetes.complications,
  outcome.type = "competing-risk",
  test = "gray"
)

## ----overview-polyreg, eval=FALSE---------------------------------------------
# fit_rr <- polyreg(
#   nuisance.model = Event(t, epsilon) ~ age + sex,
#   exposure = "fruitq1",
#   data = diabetes.complications,
#   code.exposure.ref = 0,
#   time.point = 8,
#   outcome.type = "competing-risk",
#   effect.measure1 = "RR",
#   effect.measure2 = "RR"
# )
# summary(fit_rr)

