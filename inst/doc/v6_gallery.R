## ----gallery-options, include=FALSE-------------------------------------------
knitr::opts_chunk$set(fig.width = 7, fig.height = 4.8, dpi = 96, out.width = "70%",
                      fig.align = "center", message = FALSE)

## ----gallery-setup------------------------------------------------------------
library(cifmodeling)
data("diabetes.complications", package = "cifmodeling")
gallery_data <- diabetes.complications

# Survival endpoint: first occurrence of either complication
gallery_data$d <- as.integer(gallery_data$epsilon > 0)

# Two fruit-intake groups for most figures
gallery_data$fruitq1 <- ifelse(
  gallery_data$fruitq == "Q1", "Q1", "Q2 to Q4"
)
set.seed(1)

## ----gallery-1-01, fig.alt="Default Kaplan–Meier survival curves by fruit-intake group"----
cifplot(Event(t,d) ~ fruitq1,
        data                    = gallery_data,
        outcome.type            = "survival")

## ----gallery-1-02, fig.alt="Default cumulative incidence curves for diabetic retinopathy"----
cifplot(Event(t,epsilon) ~ fruitq1,
        data                    = gallery_data,
        outcome.type            = "competing-risk")

## ----gallery-2-01, eval=FALSE-------------------------------------------------
# cifplot(Event(t,epsilon) ~ fruitq1,
#         data                    = gallery_data,
#         outcome.type            = "competing-risk",
#         add.conf                = FALSE,
#         add.risktable           = FALSE,
#         add.censor.mark         = FALSE)

## ----gallery-2-02, fig.alt="Cumulative incidence with an estimate table and competing-event marks"----
cifplot(Event(t,epsilon) ~ fruitq1,
        data                    = gallery_data,
        outcome.type            = "competing-risk",
        add.risktable           = FALSE, 
        add.estimate.table      = TRUE, 
        add.censor.mark         = FALSE, 
        add.competing.risk.mark = TRUE)

## ----gallery-2-03, eval=FALSE-------------------------------------------------
# # Extract event-2 time from data frame
# time_to_event <- extract_time_to_event(Event(t, epsilon) ~ fruitq1,
#                                        data = gallery_data,
#                                        which.event = "event2")
# 
# # Ensure named list by strata
# stopifnot(is.list(time_to_event), length(time_to_event) > 0)
# 
# # Add event-2 time marks using external event-2 time
# cifplot(Event(t, epsilon) ~ fruitq1,
#         data                    = gallery_data,
#         outcome.type            = "competing-risk",
#         add.risktable           = FALSE,
#         add.estimate.table      = TRUE,
#         add.censor.mark         = FALSE,
#         add.competing.risk.mark = TRUE,
#         competing.risk.time     = time_to_event)

## ----gallery-2-04, eval=FALSE-------------------------------------------------
# cifplot(Event(t, epsilon) ~ fruitq1,
#         data                      = gallery_data,
#         outcome.type              = "competing-risk",
#         add.risktable             = FALSE,
#         add.estimate.table        = TRUE,
#         symbol.risk.table         = "circle",
#         add.censor.mark           = FALSE,
#         add.competing.risk.mark   = TRUE,
#         shape.competing.risk.mark = 1,
#         size.competing.risk.mark  = 4,
#         competing.risk.time       = time_to_event)

## ----gallery-3-01, eval=FALSE-------------------------------------------------
# # Fit direct polytomous regression
# output1 <- polyreg(nuisance.model=Event(t,epsilon)~1, exposure="fruitq1", code.exposure.ref="Q1",
#           data=gallery_data, effect.measure1="RR", effect.measure2="RR",
#           time.point=8, outcome.type="competing-risk")
# 
# # Create a label of the risk ratio of event1
# output2 <- effect_label.polyreg(output1,
#                               event="event1",
#                               add.exposure.levels=FALSE,
#                               add.outcome=FALSE,
#                               add.conf=FALSE)
# output3 <- cifplot(Event(t,epsilon) ~ fruitq1,
#         data                    = gallery_data,
#         outcome.type            = "competing-risk")
# 
# # Add the label
# output4 <- output3$plot + ggplot2::annotate("text", x=6, y=0.8,
#                                             label=output2, hjust=1, vjust=1)
# print(output4)

## ----gallery-4-01, eval=FALSE-------------------------------------------------
# cifplot(Event(t,epsilon) ~ fruitq + fruitq1,
#         data                      = gallery_data,
#         outcome.type              = "competing-risk",
#         panel.per.variable        = TRUE)

## ----gallery-4-02, fig.alt="Separate cumulative incidence panels for retinopathy and macrovascular complications"----
cifplot(Event(t,epsilon) ~ fruitq1,
        data                      = gallery_data,
        outcome.type              = "competing-risk",
        panel.per.event           = TRUE)

## ----gallery-4-03, eval=FALSE-------------------------------------------------
# cifplot(Event(t,d) ~ fruitq1,
#         data                      = gallery_data,
#         outcome.type              = "survival",
#         panel.censoring           = TRUE)

## ----gallery-5-01, fig.alt="An inset panel zooming into the macrovascular complication CIF"----
output5 <- cifpanel(
 title.plot = c("Fruit intake and macrovascular complications", "Zoomed-in view"),
 inset.panel           = TRUE,
 formula               = Event(t, epsilon) ~ fruitq,
 data                  = diabetes.complications,
 outcome.type          = "competing-risk",
 code.events           = list(c(2,1,0), c(2,1,0)),
 label.y               = c("CIF of macrovascular complications", ""),
 label.x               = c("Years from registration", ""),
 limits.y              = list(c(0,1), c(0,0.15)),
 inset.left            = 0.40, 
 inset.bottom          = 0.45,
 inset.right           = 1.00, 
 inset.top             = 0.95,
 inset.legend.position = "none",
 legend.position       = "bottom", 
 add.conf              = FALSE
)
print(output5)

## ----gallery-6-01, eval=FALSE-------------------------------------------------
# cifplot(Event(t,epsilon) ~ fruitq,
#         data                      = gallery_data,
#         outcome.type              = "competing-risk",
#         add.conf                  = FALSE,
#         font.size                 = 16,
#         font.size.risk.table      = 3)

## ----gallery-6-02, eval=FALSE-------------------------------------------------
# cifplot(Event(t,epsilon) ~ fruitq,
#         data                      = gallery_data,
#         outcome.type              = "competing-risk",
#         add.conf                  = FALSE,
#         style                     = "bold",
#         font.family               = "serif",
#         palette                   = c("blue1", "cyan3", "navy", "deepskyblue3"))
# cifplot(Event(t,epsilon) ~ fruitq,
#         data                      = gallery_data,
#         outcome.type              = "competing-risk",
#         add.conf = FALSE,
#         style                     = "framed",
#         font.family               = "serif",
#         linewidth                 = 1.3,
#         linetype                  = TRUE,
#         palette                   = c("azure4", "gray", "black", "darkgray"))
# cifplot(Event(t,epsilon) ~ fruitq,
#         data                      = gallery_data,
#         outcome.type              = "competing-risk",
#         add.conf                  = FALSE,
#         style                     = "gray",
#         font.family               = "mono",
#         palette                   = c("cyan3", "deepskyblue4", "darkseagreen2", "deepskyblue3"))
# cifplot(Event(t,epsilon) ~ fruitq,
#         data                      = gallery_data,
#         outcome.type              = "competing-risk",
#         add.conf                  = FALSE,
#         style                     = "ggsurvfit",
#         font.family               = "mono",
#         palette                   = c("brown", "orange", "purple", "darkgoldenrod"))

## ----gallery-7-01, eval=FALSE-------------------------------------------------
# cifplot(Event(t,d) ~ fruitq1,
#         data                      = gallery_data,
#         outcome.type              = "survival",
#         label.y                   = "Survival (no complications)",
#         label.x                   = "Years from registration",
#         label.strata              = c("High intake","Low intake"),
#         level.strata              = c("Q2 to Q4","Q1"),
#         order.strata              = c("Q1", "Q2 to Q4"))

## ----gallery-7-02, fig.alt="Composite-event risk curve with customized axis ranges and ticks"----
cifplot(Event(t,d) ~ fruitq1,
        data                      = gallery_data,
        outcome.type              = "survival",
        label.y                   = "Risk of diabetes complications",
        label.x                   = "Years from registration",
        label.strata              = c("High intake","Low intake"), 
        level.strata              = c("Q2 to Q4","Q1"), 
        order.strata              = c("Q1", "Q2 to Q4"),
        type.y                    = "risk",
        limits.y                  = c(0, 0.5),
        breaks.y                  = seq(0, 0.5, by=0.1),
        limits.x                  = c(0, 8),
        breaks.x                  = 0:8,
        use.coord.cartesian       = TRUE) 

## ----gallery-8-01, eval=FALSE-------------------------------------------------
# cifplot(Event(t,d) ~ fruitq1,
#         data                      = gallery_data,
#         outcome.type              = "survival",
#         type.y                    = "cloglog")

