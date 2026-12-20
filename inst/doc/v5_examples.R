## ----worked-setup, include=FALSE----------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  fig.path = "fig/worked-",
  fig.width = 6,
  fig.height = 4,
  fig.align = "center",
  out.width = "75%"
)
if (!requireNamespace("cifmodeling", quietly = TRUE)) {
  stop("Package 'cifmodeling' is required to build this vignette.")
}
library(cifmodeling)
data("diabetes.complications", package = "cifmodeling")

# Check the output used in the explanatory paragraphs.
# Use the same checks for the event-specific and composite risk tables.
# A missing group, out-of-support time, or unavailable CI must not silently
# remove the interpretation paragraph from a published vignette.
check_eight_year_risks <- function(x, description) {
  expected <- c("Other intake", "Low intake")
  if (nrow(x) != length(expected) || anyNA(x$group) ||
      anyDuplicated(x$group) || !setequal(x$group, expected)) {
    stop(description, ": expected exactly one eight-year estimate per group.",
         call. = FALSE)
  }
  z <- as.matrix(x[, c("risk", "conf.low", "conf.high"), drop = FALSE])
  tol <- 1e-10
  if (any(!is.finite(z)) || any(z < -tol | z > 1 + tol) ||
      any(x$conf.low > x$conf.high + tol) ||
      any(x$risk < x$conf.low - tol | x$risk > x$conf.high + tol)) {
    stop(description, ": a risk or confidence limit is missing or inconsistent; ",
         "check the follow-up support and the fit's conf.status.",
         call. = FALSE)
  }
  invisible(x)
}

## ----worked-data--------------------------------------------------------------
analysis_data <- diabetes.complications
analysis_data$low_fruit <- as.integer(analysis_data$fruitq == "Q1")
analysis_data$fruit_group <- factor(
  analysis_data$low_fruit,
  levels = c(0, 1),
  labels = c("Other intake", "Low intake")
)

# Check the size of each group and the observed first-event codes.
table(
  Fruit_intake = analysis_data$fruit_group,
  First_event = factor(
    analysis_data$epsilon, levels = c(0, 1, 2),
    labels = c("Censored", "Retinopathy", "Macrovascular")
  )
)

## ----worked-cif---------------------------------------------------------------
fit_cif <- cifcurve(
  Event(t, epsilon) ~ fruit_group,
  data = analysis_data,
  outcome.type = "competing-risk",
  code.event1 = 1,
  code.event2 = 2
)


## ----worked-cif-prepare, include=FALSE----------------------------------------
at_eight <- summary(fit_cif, times = 8)
cif_eight <- data.frame(
  group = sub("^[^=]*=", "", as.character(at_eight$strata)),
  risk = 1 - at_eight$surv,
  conf.low = 1 - at_eight$upper,
  conf.high = 1 - at_eight$lower
)
check_eight_year_risks(cif_eight, "Retinopathy CIF")

## ----worked-cif-table, echo=FALSE---------------------------------------------
data.frame(
  group = cif_eight$group,
  risk_percent = round(100 * cif_eight$risk, 1),
  CI_low_percent = round(100 * cif_eight$conf.low, 1),
  CI_high_percent = round(100 * cif_eight$conf.high, 1)
)

## ----worked-cif-interpret, echo=FALSE, results='asis'-------------------------
# Estimates and limits were validated in the preceding chunk.
low <- cif_eight[cif_eight$group == "Low intake", , drop = FALSE]
other <- cif_eight[cif_eight$group == "Other intake", , drop = FALSE]
cat(sprintf(
  "**Reading the estimate.** At eight years, retinopathy occurred first with estimated probabilities of **%.1f%%** in the low-intake group and **%.1f%%** in the other-intake group. The difference between these two *point estimates* was **%+.1f percentage points**. This is a descriptive contrast, not a confidence interval or a test of the group difference.\n\n",
  100 * low$risk, 100 * other$risk,
  100 * (low$risk - other$risk)
))

## ----worked-cif-plot, fig.cap="Cumulative incidence of diabetic retinopathy by fruit-intake group", warning=FALSE, message=FALSE----
cifplot(
  fit_cif,
  type.y = "risk",
  add.risktable = FALSE,
  add.censor.mark = FALSE,
  label.x = "Years from registration",
  label.y = "Cumulative incidence of retinopathy",
  limits.x = c(0, 8)
)

## ----worked-two-events, fig.cap="Cumulative incidence of both competing events", warning=FALSE, message=FALSE----
fit_panels <- cifpanel(
  formula = Event(t, epsilon) ~ fruit_group,
  data = analysis_data,
  outcome.type = "competing-risk",
  code.events = list(c(1, 2, 0), c(2, 1, 0)),
  rows.columns.panel = c(1, 2),
  title.plot = c("Diabetic retinopathy", "Macrovascular complication"),
  legend.collect = TRUE
)
print(fit_panels)

## ----worked-gray--------------------------------------------------------------
fit_gray <- ciftest(
  Event(t, epsilon) ~ fruit_group,
  data = analysis_data,
  outcome.type = "competing-risk",
  test = "gray"
)
fit_gray

## ----worked-augmented---------------------------------------------------------
fit_augmented <- ciftest(
  Event(t, epsilon) ~ fruit_group,
  data = analysis_data,
  outcome.type = "competing-risk",
  test = "auto"
)
fit_augmented

## ----worked-test-interpret, echo=FALSE, results='asis'------------------------
p_gray <- fit_gray$p.value
p_aug <- fit_augmented$p.value
p_values <- c(p_gray, p_aug)
if (length(p_gray) != 1L || length(p_aug) != 1L ||
    any(!is.finite(p_values)) || any(p_values < 0 | p_values > 1)) {
  stop("Gray or augmented-score p-value is unavailable or invalid; ",
       "check the fitted test and analysis data.", call. = FALSE)
}
gray_evidence <- if (p_gray < 0.05) {
  "provides evidence against equal CIFs"
} else {
  "does not provide strong evidence against equal CIFs"
}
cat(sprintf(
  "**Reading the tests.** The Gray test gives **p = %s** and the augmented score test gives **p = %s**. At an illustrative 5%% threshold, the Gray result %s. A non-significant result is not proof of equal CIFs. The two procedures test the same equality of CIFs but use different scores and variance estimates; their p-values should not be compared to select whichever test happens to be significant.\n\n",
  format.pval(p_gray, digits = 3, eps = 0.001),
  format.pval(p_aug, digits = 3, eps = 0.001),
  gray_evidence
))

## ----worked-unadjusted-rr, warning=FALSE, message=FALSE-----------------------
fit_rr <- polyreg(
  nuisance.model = Event(t, epsilon) ~ 1,
  exposure = "low_fruit",
  data = analysis_data,
  code.exposure.ref = 0,
  outcome.type = "competing-risk",
  time.point = 8,
  effect.measure1 = "RR",
  effect.measure2 = "RR"
)
summary(fit_rr)

## ----worked-rr-prepare, include=FALSE-----------------------------------------
# Show only the exposure effects, not the nuisance coefficients.
event_labels <- c(event1 = "Retinopathy", event2 = "Macrovascular complication")
rr_eight <- do.call(rbind, lapply(names(event_labels), function(event) {
  estimates <- generics::tidy(
    fit_rr, event = event, conf.int = TRUE, exponentiate = TRUE
  )
  exposure_terms <- fit_rr$reporting$events[[event]]$term
  selected <- estimates[match(exposure_terms, estimates$term), , drop = FALSE]
  if (nrow(selected) != 1L || anyNA(selected$term)) {
    stop("Expected one exposure contrast per event")
  }
  data.frame(
    event = unname(event_labels[event]),
    RR = selected$estimate,
    conf.low = selected$conf.low,
    conf.high = selected$conf.high
  )
}))
rownames(rr_eight) <- NULL
if (nrow(rr_eight) != length(event_labels) ||
    anyNA(rr_eight$event) ||
    !setequal(rr_eight$event, unname(event_labels))) {
  stop("Expected one RR estimate for each competing event.", call. = FALSE)
}
rr_values <- as.matrix(rr_eight[, c("RR", "conf.low", "conf.high"), drop = FALSE])
if (any(!is.finite(rr_values)) || any(rr_values <= 0) ||
    any(rr_eight$conf.low > rr_eight$conf.high)) {
  stop("A competing-event RR or confidence interval is missing or invalid.",
       call. = FALSE)
}

## ----worked-rr-table, echo=FALSE----------------------------------------------
data.frame(
  event = rr_eight$event,
  RR = round(rr_eight$RR, 2),
  CI_low = round(rr_eight$conf.low, 2),
  CI_high = round(rr_eight$conf.high, 2)
)

## ----worked-rr-interpret, echo=FALSE, results='asis'--------------------------
for (j in seq_len(nrow(rr_eight))) {
  x <- rr_eight[j, ]
  ci_message <- if (x$conf.low <= 1 && x$conf.high >= 1) {
    "The 95% CI includes 1; both directions of association remain compatible with the data."
  } else {
    "The 95% CI does not include 1, under this model and variance estimator."
  }
  cat(sprintf(
    "For **%s**, the estimated eight-year RR was **%.2f** (95%% CI **%.2f–%.2f**). %s\n\n",
    x$event, x$RR, x$conf.low, x$conf.high, ci_message
  ))
}

## ----worked-adjusted-rr, eval=FALSE-------------------------------------------
# fit_adjusted <- polyreg(
#   nuisance.model = Event(t, epsilon) ~
#     age + sex + bmi + hba1c + diabetes_duration +
#     drug_oha + drug_insulin + sbp + ldl + hdl + tg +
#     current_smoker + alcohol_drinker + ltpa,
#   exposure = "low_fruit",
#   strata = "strata",
#   data = analysis_data,
#   code.exposure.ref = 0,
#   outcome.type = "competing-risk",
#   time.point = 8,
#   effect.measure1 = "RR",
#   effect.measure2 = "RR"
# )
# summary(fit_adjusted)

## ----worked-survival----------------------------------------------------------
analysis_data$any_complication <- as.integer(analysis_data$epsilon %in% c(1, 2))

fit_survival <- cifcurve(
  Event(t, any_complication) ~ fruit_group,
  data = analysis_data,
  outcome.type = "survival"
)

fit_logrank <- ciftest(
  Event(t, any_complication) ~ fruit_group,
  data = analysis_data,
  outcome.type = "survival",
  test = "logrank"
)
fit_logrank


## ----worked-survival-prepare, include=FALSE-----------------------------------
# Eight-year probability of any first complication, with its 95% CI.
at_eight_composite <- summary(fit_survival, times = 8)
composite_eight <- data.frame(
  group = sub("^[^=]*=", "", as.character(at_eight_composite$strata)),
  event_free = at_eight_composite$surv,
  risk = 1 - at_eight_composite$surv,
  conf.low = 1 - at_eight_composite$upper,
  conf.high = 1 - at_eight_composite$lower
)
check_eight_year_risks(composite_eight, "Composite endpoint")

## ----worked-survival-table, echo=FALSE----------------------------------------
data.frame(
  group = composite_eight$group,
  event_free_percent = round(100 * composite_eight$event_free, 1),
  any_complication_percent = round(100 * composite_eight$risk, 1),
  CI_low_percent = round(100 * composite_eight$conf.low, 1),
  CI_high_percent = round(100 * composite_eight$conf.high, 1)
)

## ----worked-survival-interpret, echo=FALSE, results='asis'--------------------
low_comp <- composite_eight[composite_eight$group == "Low intake", , drop = FALSE]
other_comp <- composite_eight[composite_eight$group == "Other intake", , drop = FALSE]
cat(sprintf(
  "**Reading the composite endpoint.** The estimated eight-year probability of either first complication was **%.1f%%** in the low-intake group and **%.1f%%** in the other-intake group. This combines two event types and should not be interpreted as the risk of retinopathy alone.\n\n",
  100 * low_comp$risk, 100 * other_comp$risk
))

## ----worked-survival-plot, fig.cap="Probability of remaining free of either complication", warning=FALSE, message=FALSE----
cifplot(
  fit_survival,
  add.risktable = FALSE,
  add.censor.mark = FALSE,
  label.x = "Years from registration",
  label.y = "Probability of no complication",
  limits.x = c(0, 8)
)

## ----worked-event-decomposition-----------------------------------------------
fit_macro <- cifcurve(
  Event(t, epsilon) ~ fruit_group,
  data = analysis_data,
  outcome.type = "competing-risk",
  code.event1 = 2,
  code.event2 = 1
)

## ----worked-decomposition-prepare, include=FALSE------------------------------
macro_at_eight <- summary(fit_macro, times = 8)
macro_eight <- data.frame(
  group = sub("^[^=]*=", "", as.character(macro_at_eight$strata)),
  risk = 1 - macro_at_eight$surv
)
check_eight <- merge(
  merge(cif_eight[c("group", "risk")], macro_eight,
        by = "group", suffixes = c("_retinopathy", "_macrovascular")),
  composite_eight[c("group", "risk")], by = "group"
)
check_eight$sum_of_CIFs <- check_eight$risk_retinopathy + check_eight$risk_macrovascular
names(check_eight)[names(check_eight) == "risk"] <- "composite_risk"

## ----worked-decomposition-table, echo=FALSE-----------------------------------
data.frame(
  group = check_eight$group,
  sum_of_CIFs_percent = round(100 * check_eight$sum_of_CIFs, 1),
  composite_risk_percent = round(100 * check_eight$composite_risk, 1)
)

## ----worked-composite-rr, warning=FALSE, message=FALSE------------------------
fit_composite_rr <- polyreg(
  nuisance.model = Event(t, any_complication) ~ 1,
  exposure = "low_fruit",
  data = analysis_data,
  code.exposure.ref = 0,
  outcome.type = "survival",
  time.point = 8,
  effect.measure1 = "RR"
)
summary(fit_composite_rr)

## ----worked-composite-rr-prepare, include=FALSE-------------------------------
# Report the exposure RR and confidence interval on the ratio scale.
composite_tidy <- generics::tidy(
  fit_composite_rr, event = "event1", conf.int = TRUE, exponentiate = TRUE
)
composite_terms <- fit_composite_rr$reporting$events$event1$term
composite_effect <- composite_tidy[
  match(composite_terms, composite_tidy$term), , drop = FALSE
]
if (nrow(composite_effect) != 1L || anyNA(composite_effect$term)) {
  stop("Expected one exposure contrast for the composite endpoint", call. = FALSE)
}
composite_values <- as.numeric(unlist(
  composite_effect[1L, c("estimate", "conf.low", "conf.high"), drop = FALSE],
  use.names = FALSE
))
if (any(!is.finite(composite_values)) || any(composite_values <= 0) ||
    composite_values[2L] > composite_values[3L]) {
  stop("The composite-endpoint RR or confidence interval is missing or invalid.",
       call. = FALSE)
}

## ----worked-composite-rr-table, echo=FALSE------------------------------------
data.frame(
  RR = round(composite_effect$estimate, 2),
  CI_low = round(composite_effect$conf.low, 2),
  CI_high = round(composite_effect$conf.high, 2)
)

## ----worked-composite-interpret, echo=FALSE, results='asis'-------------------
cat(sprintf(
  "**Reading the final RR.** Low versus other fruit intake had an estimated eight-year RR of **%.2f** (95%% CI **%.2f–%.2f**) for *either first complication*. Unlike the retinopathy RR, this effect includes macrovascular first events.\n\n",
  composite_effect$estimate, composite_effect$conf.low,
  composite_effect$conf.high
))

