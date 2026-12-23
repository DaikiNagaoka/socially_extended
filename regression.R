# Demographics and cluster membership: multinomial logistic regression
#
# Dynamic interplay between psychological and behavioural difficulties and
# social relationships: joint trajectories from deep clustering of a youth cohort
#
# Input: one row per participant with the cluster assignment (1 to 7) and the
# demographic variables measured at the first survey (age 10):
#   cluster, FemaleSex, age_month, IQ_WISC, child_has_any_siblings,
#   Education_Mother, Education_Father, Household_Income
# For each demographic variable, a multinomial logistic regression model is
# fitted with cluster membership as the outcome (reference: the largest
# cluster, Average). Missing values are handled with multiple imputation by
# chained equations (30 imputed datasets), and the results are pooled with
# Rubin's rules.

library(dplyr)
library(nnet)
library(mice)
library(broom)

participants <- read.csv("processed_data/processed_participants.csv")

# Cluster numbers 1 to 7 from the consensus clustering
cluster_labels <- c("Distrust", "Normative", "Average", "Multigeneration",
                    "Somatisation", "Severe", "Resilient")

data_logistic <-
  participants %>%
  mutate(
    Education_Mother = factor(
      Education_Mother,
      levels = c("Vocational school or two-year college", "University", "High school or less")
      ),
    Education_Father = factor(
      Education_Father,
      levels = c("Vocational school or two-year college", "University", "High school or less")
      ),
    Household_Income = factor(
      Household_Income,
      levels = c("5 to 9.99 million yen", "10 million yen or more", "0 to 4.99 million yen")
    ),
    cluster = factor(
      cluster,
      levels = 1:7,
      labels = cluster_labels
    ),
    cluster = factor(
      cluster,
      levels = c("Average", "Normative", "Multigeneration", "Somatisation", "Distrust", "Resilient", "Severe")
    ),
    age_month = as.numeric(scale(age_month)),
    IQ_WISC = as.numeric(scale(IQ_WISC))
  )%>%
  select(
    cluster,
    FemaleSex, age_month, IQ_WISC,
    child_has_any_siblings,
    Education_Mother, Education_Father, Household_Income
  )

# Multiple imputation ----
# The imputation model includes all independent variables and the outcome.
init  <- mice(data_logistic, maxit = 0)
meth  <- init$method
predM <- init$predictorMatrix

imp <- mice(
  data       = data_logistic,
  m          = 30,
  maxit = 10,
  method     = meth,
  predictorMatrix = predM,
  seed       = 2025,
  printFlag  = FALSE
)

# One model per demographic variable, pooled over the imputed datasets ----
variables <- setdiff(names(data_logistic), "cluster")

results_list <- lapply(variables, function(v) {
  call    <- substitute(multinom(cluster ~ VAR, trace = FALSE), list(VAR = as.name(v)))
  fit_imp <- with(imp, eval(call))

  pooled <- pool(fit_imp)
  sumtab <- summary(pooled, conf.int = TRUE, exponentiate = FALSE)

  sumtab <- sumtab[ sumtab$term != "(Intercept)", ]

  df <- as.data.frame(sumtab)
  if (!"y.level" %in% names(df)) {
    # Some versions of mice do not return the outcome level (cluster) of each
    # row. It is recovered from the fitted models, after checking that the
    # rows are in the same order.
    tidied <- lapply(fit_imp$analyses, function(m) {
      tm <- broom::tidy(m)
      tm[tm$term != "(Intercept)", ]
    })
    stopifnot(isTRUE(all.equal(rowMeans(sapply(tidied, function(tm) tm$estimate)), df$estimate)))
    df$y.level <- tidied[[1]]$y.level
  }
  df$predictor <- v
  rownames(df) <- NULL
  df
})

results_pooled <- bind_rows(results_list)

# Odds ratios and 95% confidence intervals (estimate +/- 1.96 standard errors)
results_pooled$OR <- exp(results_pooled$estimate)
results_pooled$OR_lower <- exp(results_pooled$estimate - qnorm(0.975) * results_pooled$std.error)
results_pooled$OR_upper <- exp(results_pooled$estimate + qnorm(0.975) * results_pooled$std.error)

print(
  results_pooled %>%
    mutate(across(c(OR, OR_lower, OR_upper), ~ round(.x, 2)), p.value = signif(p.value, 2)) %>%
    select(predictor, term, y.level, OR, OR_lower, OR_upper, p.value)
)
write.csv(results_pooled, "regression_results.csv", row.names = FALSE)

# Forest plot (Fig 3) ----
# Requires the ggforestplot package (https://github.com/NightingaleHealth/ggforestplot)
if (requireNamespace("ggforestplot", quietly = TRUE)) {
  library(ggforestplot)
  library(ggplot2)

  my_palette <- c(
    "Normative" = "#d4a017",
    "Multigeneration" = "#4DB6AC",
    "Somatisation" = "#4FC3F7",
    "Distrust" = "#EC7063",
    "Resilient" = "#EC6FD8",
    "Severe" = "#BAA3E0"
  )

  results_plot <-
    results_pooled %>%
    mutate(y.level = factor(y.level,
                            levels = rev(c("Normative", "Multigeneration","Somatisation","Distrust","Resilient","Severe"))))

  p <- results_plot %>%
    forestplot(
      df       = .,
      name     = term,
      estimate = estimate,
      se       = std.error,
      logodds  = TRUE,
      colour   = y.level,
      shape    = y.level,
      pvalue   = p.value,
      psignif  = 0.005,
      xlab     = 'OR (95% CI)'
    ) +
    scale_colour_manual(values = my_palette) +
    scale_shape_manual(values = seq_along(my_palette))
  print(p)
}
