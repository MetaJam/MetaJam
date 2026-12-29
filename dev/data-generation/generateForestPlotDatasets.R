# Generate the forest plot builder example datasets.

output_dir <- file.path("dev", "data-generation")

# Subgroup Analysis ---------------------------------------------------------
# Fix the random seed so the simulated studies are reproducible across runs.
set.seed(12)

k_studies <- 30

# Simulate 30 RCTs with four study-level subgroupings, including one
# single-study subgroup (Region = "Other") to illustrate non-estimable
# heterogeneity statistics ("—"). Shuffle control, followup, and rob with
# sample() so the subgroupings are mixed independently across studies.
studies <- tibble::tibble(
  region = rep(
    c("Europe", "North America", "Asia", "Other"),
    c(13, 10, 6, 1)
  ) |>
    forcats::fct(),
  control = rep(c("Placebo", "Usual care"), c(16, 14)) |>
    forcats::fct() |>
    sample(),
  followup = rep(
    c("< 3 months", "3\u20136 months", "> 6 months"),
    c(10, 12, 8)
  ) |>
    forcats::fct() |>
    sample(),
  rob = rep(c("Low", "Some concerns", "High"), c(11, 11, 8)) |>
    forcats::fct() |>
    sample(),
  n_e = sample(35:95, k_studies, replace = TRUE),
  n_c = sample(35:95, k_studies, replace = TRUE)
) |>
  dplyr::mutate(
    # Build each study's underlying true SMD from a small positive baseline
    # (0.20), adding tiny shifts for region and control type (not enough for a
    # significant subgroup difference), larger shifts for follow-up duration
    # and risk of bias, plus random between-study heterogeneity (mean = 0,
    # sd = 0.11).
    true_smd = 0.20 +
      dplyr::recode_values(
        region,
        "Europe" ~ 0.00,
        "North America" ~ 0.04,
        "Asia" ~ 0.02,
        "Other" ~ -0.05
      ) +
      dplyr::recode_values(
        control,
        "Placebo" ~ -0.05,
        "Usual care" ~ 0.05
      ) +
      dplyr::recode_values(
        followup,
        "< 3 months" ~ 0.18,
        "3\u20136 months" ~ 0.00,
        "> 6 months" ~ -0.40
      ) +
      dplyr::recode_values(
        rob,
        "Low" ~ -0.26,
        "Some concerns" ~ 0.02,
        "High" ~ 0.45
      ) +
      rnorm(k_studies, mean = 0, sd = 0.11),
    # Generate realistic arm SDs near a shared study SD (within +/-8% so the
    # two arms are close without being identical).
    sd_pooled = runif(k_studies, min = 4.5, max = 7.5),
    sd_c = sd_pooled * runif(k_studies, min = 0.92, max = 1.08),
    sd_e = sd_pooled * runif(k_studies, min = 0.92, max = 1.08),
    # Generate control means near 20, then reverse the SMD formula
    # (mean_e = mean_c + true_smd * sd_pooled) and add within-study sampling
    # error matching the two-group standard error.
    mean_c = rnorm(k_studies, mean = 20, sd = 2),
    mean_e = mean_c +
      true_smd * sd_pooled +
      rnorm(k_studies, sd = sd_pooled * sqrt(1 / n_e + 1 / n_c))
  )

# Fit the overall random-effects meta-analysis across all 30 studies.
meta_overall <- meta::metacont(
  n.e = studies$n_e,
  mean.e = studies$mean_e,
  sd.e = studies$sd_e,
  n.c = studies$n_c,
  mean.c = studies$mean_c,
  sd.c = studies$sd_c,
  sm = "SMD",
  common = FALSE
)

subgroup_vars <- c(
  "Region" = "region",
  "Control type" = "control",
  "Follow-up duration" = "followup",
  "Risk of bias" = "rob"
)

# Run a separate random-effects subgroup analysis for each variable, estimating
# a separate tau^2 within each subgroup (tau.common = FALSE) rather than
# sharing one value across all levels. For the single-study subgroup (k = 1),
# heterogeneity is not estimable (NA) and is displayed as an em dash. Stack
# each block as: heading row, subgroup item rows, and one blank spacer row.
subgroup_rows <- purrr::imap(subgroup_vars, \(var, label) {
  m <- meta::metacont(
    n.e = studies$n_e,
    mean.e = studies$mean_e,
    sd.e = studies$sd_e,
    n.c = studies$n_c,
    mean.c = studies$mean_c,
    sd.c = studies$sd_c,
    sm = "SMD",
    common = FALSE,
    subgroup = studies[[var]],
    tau.common = FALSE
  )

  # Keep SMD and CIs numeric with round(); format Tau^2 and I^2 as text with
  # style_number() to preserve trailing zeros, "%", and em dashes for k = 1.
  dplyr::bind_rows(
    tibble::tibble(
      "Subgroup" = label,
      "Row Type" = "heading",
      "Subgroup P" = gtsummary::style_pvalue(m$pval.Q.b.random, digits = 3)
    ),
    tibble::tibble(
      "Subgroup" = m$subgroup.levels,
      "Row Type" = "item",
      "SMD" = round(m$TE.random.w, 3),
      "Lower 95% CI" = round(m$lower.random.w, 3),
      "Upper 95% CI" = round(m$upper.random.w, 3),
      "Studies" = m$k.w,
      "Participants" = m$n.e.w + m$n.c.w,
      "Tau\u00b2" = gtsummary::style_number(
        m$tau2.w,
        digits = 2,
        na = "\u2014"
      ),
      "I\u00b2" = gtsummary::style_number(
        m$I2.w,
        digits = 1,
        scale = 100,
        suffix = "%",
        na = "\u2014"
      )
    ),
    tibble::tibble("Subgroup" = NA_character_)
  )
}) |>
  purrr::list_rbind()

overall_row <- tibble::tibble(
  "Subgroup" = "Overall",
  "Row Type" = "summary",
  "SMD" = round(meta_overall$TE.random, 3),
  "Lower 95% CI" = round(meta_overall$lower.random, 3),
  "Upper 95% CI" = round(meta_overall$upper.random, 3),
  "Studies" = meta_overall$k,
  "Participants" = sum(meta_overall$n.e + meta_overall$n.c),
  "Tau\u00b2" = gtsummary::style_number(meta_overall$tau2, digits = 2),
  "I\u00b2" = gtsummary::style_number(
    meta_overall$I2,
    digits = 1,
    scale = 100,
    suffix = "%"
  )
)

subgroup_analysis <- dplyr::bind_rows(subgroup_rows, overall_row) |>
  dplyr::select(
    "Subgroup",
    "Row Type",
    "SMD",
    "Lower 95% CI",
    "Upper 95% CI",
    "Studies",
    "Participants",
    "Tau\u00b2",
    "I\u00b2",
    "Subgroup P"
  ) |>
  dplyr::mutate(
    "Row Type" = forcats::fct(
      `Row Type`,
      levels = c("heading", "item", "summary")
    ),
    dplyr::across(
      dplyr::all_of(c("Tau\u00b2", "I\u00b2", "Subgroup P")),
      forcats::fct
    )
  )

attr(subgroup_analysis$Subgroup, "jmv-id") <- TRUE

subgroup_descriptions <- c(
  "Row Type" = "Row styling (heading, item, or summary)",
  "SMD" = "Pooled standardized mean difference",
  "Lower 95% CI" = paste(
    "Lower limit of the 95% confidence interval for the standardized mean",
    "difference"
  ),
  "Upper 95% CI" = paste(
    "Upper limit of the 95% confidence interval for the standardized mean",
    "difference"
  ),
  "Studies" = "Number of studies",
  "Participants" = "Number of participants",
  "Tau\u00b2" = "Between-study variance",
  "I\u00b2" = "Percentage of variation due to heterogeneity",
  "Subgroup P" = "P-value for subgroup differences"
)

for (variable in names(subgroup_descriptions)) {
  attr(subgroup_analysis[[variable]], "jmv-desc") <-
    subgroup_descriptions[[variable]]
}

jmvReadWrite::write_omv(
  subgroup_analysis,
  file.path(output_dir, "SubgroupAnalysis.omv"),
  frcWrt = TRUE
)

# Logistic Regression -------------------------------------------------------
set.seed(2026)

n_patients <- 1000

# Simulate a cohort of 1,000 participants with two continuous predictors
# (age per 10 years, BMI per 5 kg/m^2) and four categorical predictors,
# then draw a binary outcome from a logistic model with both risk (OR > 1)
# and protective (OR < 1) effects.
cohort <- tibble::tibble(
  age10 = rnorm(n_patients, mean = 5.5, sd = 1.2),
  sex = sample(
    forcats::fct(c("Female", "Male")),
    n_patients,
    replace = TRUE,
    prob = c(0.52, 0.48)
  ),
  bmi5 = rnorm(n_patients, mean = 5.4, sd = 0.9),
  smoking = sample(
    forcats::fct(c("Never", "Former", "Current")),
    n_patients,
    replace = TRUE,
    prob = c(0.48, 0.28, 0.24)
  ),
  activity = sample(
    forcats::fct(c("Low", "Moderate", "High")),
    n_patients,
    replace = TRUE,
    prob = c(0.35, 0.40, 0.25)
  ),
  stage = sample(
    forcats::fct(c("Stage I", "Stage II", "Stage III")),
    n_patients,
    replace = TRUE,
    prob = c(0.45, 0.35, 0.20)
  )
) |>
  dplyr::mutate(
    # Compute each participant's log odds (linear predictor) with both risk
    # (positive beta -> OR > 1) and protective (negative beta -> OR < 1)
    # effects, convert log odds to probability with plogis() (inverse logit),
    # and draw binary 0/1 outcomes with rbinom(..., size = 1).
    lin_pred = -4.6 +
      0.34 * age10 +
      0.14 * (sex == "Male") +
      0.24 * bmi5 +
      0.32 * (smoking == "Former") +
      0.88 * (smoking == "Current") -
      0.32 * (activity == "Moderate") -
      0.72 * (activity == "High") +
      0.62 * (stage == "Stage II") +
      1.25 * (stage == "Stage III"),
    event = rbinom(n_patients, size = 1, prob = plogis(lin_pred))
  )

fit <- glm(
  event ~ age10 + sex + bmi5 + smoking + activity + stage,
  data = cohort,
  family = binomial()
)

# Extract exponentiated ORs, 95% CIs, p-values, heading rows, reference rows
# (OR = 1), and category counts in one step via broom.helpers::tidy_plus_plus().
# Leave N and Events (%) blank on heading rows and continuous predictors.
logistic_regression <- broom.helpers::tidy_plus_plus(
  fit,
  exponentiate = TRUE,
  add_header_rows = TRUE,
  variable_labels = c(
    age10 = "Age (per 10 years)",
    sex = "Sex",
    bmi5 = "BMI (per 5 kg/m\u00b2)",
    smoking = "Smoking status",
    activity = "Physical activity",
    stage = "Disease stage"
  )
) |>
  dplyr::mutate(
    is_item = dplyr::coalesce(!header_row, FALSE),
    "Variable" = dplyr::if_else(
      dplyr::coalesce(reference_row, FALSE),
      paste0(label, " (Ref.)"),
      label
    ),
    "Row Type" = dplyr::if_else(is_item, "item", "heading") |>
      forcats::fct(levels = c("heading", "item")),
    "Odds Ratio" = round(estimate, 3),
    "Lower 95% CI" = round(conf.low, 3),
    "Upper 95% CI" = round(conf.high, 3),
    "N" = dplyr::if_else(is_item, n_obs, NA),
    "Events (%)" = dplyr::if_else(
      is_item,
      sprintf("%d (%.1f%%)", n_event, 100 * n_event / n_obs),
      NA_character_
    ) |>
      forcats::fct(),
    "P-value" = gtsummary::style_pvalue(p.value, digits = 3) |>
      forcats::fct(),
    .keep = "none"
  ) |>
  dplyr::select(-is_item) |>
  # Drop the "broom.helpers" subclass so jmvReadWrite::write_omv() accepts it.
  tibble::as_tibble()

attr(logistic_regression$Variable, "jmv-id") <- TRUE

logistic_descriptions <- c(
  "Row Type" = "Row styling (heading or item)",
  "Odds Ratio" = "Adjusted odds ratio",
  "Lower 95% CI" = paste(
    "Lower limit of the 95% confidence interval",
    "for the odds ratio"
  ),
  "Upper 95% CI" = paste(
    "Upper limit of the 95% confidence interval",
    "for the odds ratio"
  ),
  "N" = "Number of participants",
  "Events (%)" = "Number and percentage of events",
  "P-value" = "P-value for the adjusted odds ratio"
)

for (variable in names(logistic_descriptions)) {
  attr(logistic_regression[[variable]], "jmv-desc") <-
    logistic_descriptions[[variable]]
}

jmvReadWrite::write_omv(
  logistic_regression,
  file.path(output_dir, "LogisticRegression.omv"),
  frcWrt = TRUE
)
