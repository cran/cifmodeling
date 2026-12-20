## ----reporting-setup, include=FALSE-------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
gtsummary_ready <- requireNamespace("gtsummary", quietly = TRUE) &&
  utils::packageVersion("gtsummary") >= "2.6.1"
cifreport_ready <- gtsummary_ready &&
  "cifreport" %in% getNamespaceExports("cifmodeling")
regression_ready <- gtsummary_ready &&
  requireNamespace("broom.helpers", quietly = TRUE) &&
  utils::packageVersion("broom.helpers") >= "1.20.0"

## ----reporting-save-file, eval=FALSE------------------------------------------
# data("diabetes.complications", package = "cifmodeling")
# cifreport(
#   diabetes.complications,
#   outcomes = list(Retinopathy = list(
#     time = "t", event = "epsilon", outcome.type = "competing-risk",
#     time.point = 8
#   )),
#   exposure = "fruitq1",
#   characteristics = c("age", "sex"),
#   filename.cifreport = file.path(tempdir(), "diabetes-report.docx")
# )

## ----reporting-report, eval=cifreport_ready-----------------------------------
library(cifmodeling)
data("diabetes.complications", package = "cifmodeling")

cohort <- transform(diabetes.complications, all_event = epsilon != 0)

report <- cifreport(
  cohort,
  exposure = c("Fruit intake" = "fruitq1"),
  code.exposure.ref = 0,
  characteristics = c("age", "sex"),
  outcomes = list(
    Retinopathy = list(
      time = "t", event = "epsilon", outcome.type = "competing-risk",
      time.point = c(4, 8)
    ),
    "Complication-free survival" = list(
      time = "t", event = "all_event", outcome.type = "survival",
      time.point = c(3, 8)
    )
  ),
  overall = TRUE
)

# Estimated probabilities at the requested time points (Table 3)
report$tables$All[["Fruit intake"]]$table3

## ----reporting-status, eval=cifreport_ready-----------------------------------
head(report$status)

## ----reporting-report-figure, eval=cifreport_ready, fig.cap="Retinopathy cumulative incidence figure produced by cifreport()", fig.width=7, fig.height=5, warning=FALSE, message=FALSE----
report_figure <- report$figures$All[["Fruit intake"]][["Retinopathy"]]
if (is.null(report_figure)) {
  stop("The retinopathy figure was not returned by cifreport().")
}
print(report_figure)

## ----reporting-options, eval=FALSE--------------------------------------------
# cifreport(
#   cohort,
#   outcomes = list(Retinopathy = list(
#     time = "t", event = "epsilon", outcome.type = "competing-risk",
#     time.point = 8
#   )),
#   exposure = "fruitq1",
#   subgroup = "sex",
#   subset.condition = "age >= 50",
#   label.strata = c("0" = "Other intake", "1" = "Low intake"),
#   cifplot.args = list(label.x = "Years", add.risktable = FALSE),
#   filename.cifreport = NULL
# )

## ----reporting-cif-table, eval=gtsummary_ready--------------------------------
library(cifmodeling)
library(gtsummary)
data("diabetes.complications", package = "cifmodeling")

set.seed(1)
report_data <- diabetes.complications[
  sample.int(nrow(diabetes.complications), 200L),
]
report_data$fruitq1 <- factor(
  report_data$fruitq1, levels = c(0, 1),
  labels = c("Other intake", "Low intake")
)

curve <- cifcurve(
  Event(t, epsilon) ~ fruitq1, data = report_data,
  outcome.type = "competing-risk"
)

cif_table <- tbl_survfit(
  curve, times = c(4, 8), type = "risk",
  label_header = "**{time}-year CIF**"
)
cif_table

## ----reporting-student, eval=gtsummary_ready----------------------------------
student_curve <- cifcurve(
  Event(t, epsilon) ~ fruitq1, data = report_data,
  outcome.type = "competing-risk",
  error = "if", conf.dist = "t", conf.type = "log-log"
)

student_table <- tbl_survfit(
  student_curve, times = c(4, 8), type = "risk",
  label_header = "**{time}-year CIF**"
) |>
  modify_footnote_header(
    columns = all_stat_cols(),
    footnote = paste(
      "95% pointwise IF-t intervals; log-log transformation of 1 - CIF;",
      "deletion allocation for degrees of freedom."
    )
  )
student_table

## ----reporting-diagnostics, eval=gtsummary_ready------------------------------
s <- summary(student_curve, times = c(4, 8), extend = TRUE)
data.frame(
  group = s$strata, time = s$time,
  df = s$df, interval_status = s$conf.status
)

## ----reporting-tests, eval=gtsummary_ready------------------------------------
tests <- list(
  Gray = ciftest(Event(t, epsilon) ~ fruitq1, report_data,
                 test = "gray", tau = 8),
  Early = ciftest(Event(t, epsilon) ~ fruitq1, report_data,
                  test = "score", rho = 1, gamma = 0, tau = 8),
  Late = ciftest(Event(t, epsilon) ~ fruitq1, report_data,
                 test = "score", rho = 0, gamma = 1, tau = 8)
)

test_results <- do.call(rbind, lapply(names(tests), function(name) {
  x <- generics::tidy(tests[[name]])
  data.frame(test = name, statistic = x$statistic, p.value = x$p.value)
}))

as_gtsummary(test_results) |>
  modify_header(
    test = "**Curve comparison through 8 years**",
    statistic = "**Statistic**", p.value = "**p-value**"
  ) |>
  modify_fmt_fun(p.value = label_style_pvalue(digits = 3))

## ----reporting-export-cif, eval=FALSE-----------------------------------------
# gt::gtsave(gtsummary::as_gt(student_table), "cif-table.html")
# flextable::save_as_docx(
#   gtsummary::as_flex_table(student_table),
#   path = "cif-table.docx"
# )

## ----reporting-regression, eval=regression_ready------------------------------
library(cifmodeling)
library(gtsummary)
data("diabetes.complications", package = "cifmodeling")

regression_data <- diabetes.complications
regression_data$fruitq1 <- factor(
  regression_data$fruitq1, levels = c(0, 1),
  labels = c("Other intake", "Low intake")
)
attr(regression_data$fruitq1, "label") <- "Fruit intake"

fit <- polyreg(
  nuisance.model = Event(t, epsilon) ~ age + sex,
  exposure = "fruitq1", code.exposure.ref = "Other intake",
  data = regression_data, time.point = 8,
  effect.measure1 = "RR", effect.measure2 = "RR"
)

retinopathy_table <- tbl_regression(fit, exponentiate = TRUE)
retinopathy_table

## ----reporting-two-events, eval=regression_ready------------------------------
macrovascular_table <- tbl_regression(
  fit, exponentiate = TRUE, event = "event2"
)
tbl_merge(
  list(retinopathy_table, macrovascular_table),
  tab_spanner = c("**Retinopathy**", "**Macrovascular complications**")
)

## ----reporting-mixed-measures, eval=FALSE-------------------------------------
# fit_mixed <- polyreg(
#   nuisance.model = Event(t, epsilon) ~ age + sex,
#   exposure = "fruitq1", code.exposure.ref = "Other intake",
#   data = regression_data, time.point = 8,
#   effect.measure1 = "RR", effect.measure2 = "SHR"
# )
# tbl_merge(
#   list(tbl_regression(fit_mixed, exponentiate = TRUE),
#        tbl_regression(fit_mixed, exponentiate = TRUE, event = "event2")),
#   tab_spanner = c("**Retinopathy (RR)**", "**Macrovascular (SHR)**")
# )

## ----reporting-regression-labels, eval=regression_ready-----------------------
tbl_regression(
  fit, exponentiate = TRUE, conf.level = fit$conf.int,
  label = list(fruitq1 ~ "Low fruit intake versus other intake")
)

## ----reporting-modelsummary, eval=FALSE---------------------------------------
# modelsummary::msummary(
#   as_modelsummary(fit, event = "event1"),
#   exponentiate = TRUE,
#   estimate = "{estimate} [{conf.low}, {conf.high}]",
#   statistic = NULL
# )

## ----reporting-export-regression, eval=FALSE----------------------------------
# gt::gtsave(gtsummary::as_gt(retinopathy_table), "regression-table.html")
# flextable::save_as_docx(
#   gtsummary::as_flex_table(retinopathy_table),
#   path = "regression-table.docx"
# )

