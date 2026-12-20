## ----v8-formulas, eval=FALSE--------------------------------------------------
# library(cifmodeling)
# data(diabetes.complications)
# 
# curve <- cifcurve(
#   Event(t, epsilon) ~ fruitq1,
#   data = diabetes.complications,
#   outcome.type = "competing-risk"
# )
# 
# fit <- polyreg(
#   nuisance.model = Event(t, epsilon) ~ age + sex,
#   exposure = "fruitq1",
#   data = diabetes.complications,
#   outcome.type = "competing-risk",
#   effect.measure1 = "RR",
#   effect.measure2 = "RR",
#   time.point = 8
# )

## ----v8-adtte, eval=FALSE-----------------------------------------------------
# # Illustrative ADTTE dataset: AVAL, CNSR, and ARM are its columns.
# curve_adtte <- cifcurve(
#   Event(AVAL, CNSR) ~ ARM,
#   data = adtte,
#   outcome.type = "survival",
#   code.event1 = 0,
#   code.censoring = 1
# )
# 
# fit_adtte <- polyreg(
#   nuisance.model = Event(AVAL, CNSR) ~ 1,
#   exposure = "ARM",
#   data = adtte,
#   outcome.type = "survival",
#   time.point = 12,                 # Adapt to the endpoint's time unit.
#   code.event1 = 0,
#   code.censoring = 1,
#   code.exposure.ref = "Placebo"    # Replace with an observed ARM level.
# )

