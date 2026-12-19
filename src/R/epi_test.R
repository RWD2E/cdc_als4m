rm(list=ls()); gc()
setwd("C:/repos/cdc_als4m")

pacman::p_load(
  tidyverse,
  scales,
  ggrepel,
  gt,
  nlme
)

path_to_data<-"C:/repos/cdc_als4m/data"
path_to_res<-"C:/repos/cdc_als4m/res"

# ty<-""
# ty<-"t1"
ty<-"t2"

dat<-readRDS(
  file.path(
    path_to_data,
    paste0(ty,"dmals_annual.rda")
  )
) %>%
  filter(
    YEAR <= 2021 & YEAR >= 2011
  )


# ==========================================================
# PREPARE AGE- AND SEX-ADJUSTED PREVALENCE ESTIMATES
# ==========================================================

# Replace with the exact prevalence METRIC label in your data
metric_name <- "PREVALENCE"

prev <- dat %>%
  filter(
    ESTIMATE_TYPE == "ADJUSTED",
    METRIC == metric_name
  ) %>%
  mutate(
    curve = case_when(
      OUTCOME == "ALS"  & POPULATION == "ALL"  ~ "ALS_general",
      OUTCOME == "ALS"  & POPULATION == "DM" ~ "ALS_T2DM",
      OUTCOME == "DM" & POPULATION == "ALL"  ~ "T2DM_general",
      OUTCOME == "DM" & POPULATION == "ALS"  ~ "T2DM_ALS",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(curve)) %>%
  transmute(
    YEAR = as.numeric(YEAR),
    curve,
    rate = as.numeric(ESTIMATE),
    LCL = as.numeric(LCL),
    UCL = as.numeric(UCL)
  )

# Check data validity
stopifnot(
  nrow(prev) > 0,
  !anyNA(prev),
  all(prev$rate > 0),
  all(prev$LCL > 0),
  all(prev$UCL >= prev$LCL),
  all(prev$rate >= prev$LCL),
  all(prev$rate <= prev$UCL),
  !anyDuplicated(prev[c("YEAR", "curve")])
)

# Ensure four curves are present in each year
expected_curves <- c(
  "ALS_general", "ALS_T2DM",
  "T2DM_general", "T2DM_ALS"
)

stopifnot(
  setequal(unique(prev$curve), expected_curves)
)

year_counts <- prev %>%
  count(YEAR)

stopifnot(all(year_counts$n == 4))

# Convert to wide format
prev_wide <- prev %>%
  select(YEAR, curve, rate) %>%
  pivot_wider(
    names_from = curve,
    values_from = rate
  ) %>%
  arrange(YEAR)

print(prev_wide)



# ==========================================================
# COMPARE ANNUAL RELATIVE PREVALENCE GROWTH
# ==========================================================

compare_growth <- function(
    data,
    subgroup_col,
    general_col,
    hypothesis,
    nw_lag = 1) {
  
  d <- data %>%
    arrange(YEAR) %>%
    mutate(
      t = YEAR - min(YEAR),
      subgroup = .data[[subgroup_col]],
      general = .data[[general_col]],
      ratio = subgroup / general,
      log_ratio = log(ratio)
    )
  
  stopifnot(
    all(is.finite(d$log_ratio)),
    all(d$subgroup > 0),
    all(d$general > 0)
  )
  
  # Trend in log prevalence ratio
  model <- lm(log_ratio ~ t, data = d)
  
  # Account for residual serial correlation
  V <- sandwich::NeweyWest(
    model,
    lag = nw_lag,
    prewhite = FALSE,
    adjust = TRUE
  )
  
  delta <- unname(coef(model)["t"])
  se <- sqrt(V["t", "t"])
  
  df <- nrow(d) - 2
  stat <- delta / se
  critical <- qt(0.975, df)
  
  tibble(
    hypothesis = hypothesis,
    log_growth_difference = delta,
    growth_factor_ratio = exp(delta),
    ratio_LCL = exp(delta - critical * se),
    ratio_UCL = exp(delta + critical * se),
    
    # Difference in multiplicative growth factors,
    # expressed as a percentage
    relative_growth_advantage = 100 * (exp(delta) - 1),
    
    p_one_sided = pt(
      stat, df = df, lower.tail = FALSE
    ),
    p_two_sided = 2 * pt(
      -abs(stat), df = df
    )
  )
}

# H1: ALS prevalence among T2DM vs general ALS
test1 <- compare_growth(
  prev_wide,
  subgroup_col = "ALS_T2DM",
  general_col = "ALS_general",
  hypothesis = "H1: ALS | T2DM vs general ALS"
)

# H2: T2DM prevalence among ALS vs general T2DM
test2 <- compare_growth(
  prev_wide,
  subgroup_col = "T2DM_ALS",
  general_col = "T2DM_general",
  hypothesis = "H2: T2DM | ALS vs general T2DM"
)

growth_tests <- bind_rows(test1, test2)

# Adjust for two primary hypothesis tests
growth_tests <- growth_tests %>%
  mutate(
    p_one_sided_holm = p.adjust(
      p_one_sided, method = "holm"
    ),
    p_two_sided_holm = p.adjust(
      p_two_sided, method = "holm"
    )
  )

print(growth_tests, width = Inf)


# ==========================================================
# ESTIMATE APC FOR ALL FOUR CURVES
# Using Newey-West HAC standard errors
# ==========================================================

get_apc <- function(d, nw_lag = 1) {
  
  d <- d %>% arrange(YEAR)
  
  d$t <- d$YEAR - min(d$YEAR)
  
  # Log-linear regression
  model <- lm(log(rate) ~ t, data = d)
  
  # Newey-West HAC covariance matrix
  V <- sandwich::NeweyWest(
    model,
    lag = nw_lag,
    prewhite = FALSE,
    adjust = TRUE
  )
  
  # Extract coefficient and HAC standard error
  beta <- unname(coef(model)["t"])
  se <- sqrt(V["t", "t"])
  
  # Degrees of freedom
  df <- df.residual(model)
  critical <- qt(0.975, df)
  
  # Two-sided test of temporal trend
  p <- 2 * pt(
    -abs(beta / se),
    df = df
  )
  
  tibble(
    curve = unique(d$curve),
    
    APC = 100 * (exp(beta) - 1),
    
    LCL = 100 * (exp(beta - critical * se) - 1),
    
    UCL = 100 * (exp(beta + critical * se) - 1),
    
    p_trend = p,
    
    n_years = nrow(d)
  )
}

# ==========================================================
# APPLY TO ALL FOUR PREVALENCE CURVES
# ==========================================================

apc_results <- prev %>%
  group_by(curve) %>%
  group_split() %>%
  purrr::map_dfr(~ get_apc(.x, nw_lag = 1))

print(apc_results)

# ==========================================================
# INTEGRATE APC RESULTS AND GROWTH COMPARISONS
# ==========================================================

# Step 1. Format individual APC estimates
apc_formatted <- apc_results %>%
  mutate(
    APC_CI = sprintf(
      "%.2f (%.2f, %.2f)",
      APC, LCL, UCL
    )
  ) %>%
  select(curve, APC_CI)

# Step 2. Define the comparison pairs
comparison_map <- tibble(
  comparison = c(
    "ALS among T2DM vs. general ALS",
    "T2DM among ALS vs. general T2DM"
  ),
  subgroup_curve = c(
    "ALS_T2DM",
    "T2DM_ALS"
  ),
  general_curve = c(
    "ALS_general",
    "T2DM_general"
  )
)

# Step 3. Join APC estimates for both populations
integrated_table <- comparison_map %>%
  left_join(
    apc_formatted %>%
      rename(
        subgroup_curve = curve,
        `Subgroup APC (95% CI)` = APC_CI
      ),
    by = "subgroup_curve"
  ) %>%
  left_join(
    apc_formatted %>%
      rename(
        general_curve = curve,
        `General APC (95% CI)` = APC_CI
      ),
    by = "general_curve"
  )

# Step 4. Add formal growth-comparison results
# Match by row order using an explicit hypothesis key
growth_formatted <- growth_tests %>%
  mutate(
    comparison_id = c("H1", "H2"),
    `Relative growth advantage (%)` = sprintf(
      "%.2f", relative_growth_advantage
    ),
    `Growth ratio (95% CI)` = sprintf(
      "%.3f (%.3f, %.3f)",
      growth_factor_ratio,
      ratio_LCL,
      ratio_UCL
    ),
    `P-value` = if_else(
      p_two_sided < 0.001,
      "<0.001",
      sprintf("%.3f", p_two_sided)
    )
  ) %>%
  select(
    comparison_id,
    `Relative growth advantage (%)`,
    `Growth ratio (95% CI)`,
    `P-value`
  )

integrated_table <- integrated_table %>%
  mutate(comparison_id = c("H1", "H2")) %>%
  left_join(growth_formatted, by = "comparison_id") %>%
  select(
    Comparison = comparison,
    `Subgroup APC (95% CI)`,
    `General APC (95% CI)`,
    `Relative growth advantage (%)`,
    `Growth ratio (95% CI)`,
    `P-value`
  )

print(integrated_table, width = Inf)


integrated_table %>%
  gt() %>%
  # tab_header(
  #   title = "Temporal Trends in ALS and T2DM Prevalence",
  #   subtitle = "Annual Percentage Changes and Between-Population Growth Comparisons"
  # ) %>%
  cols_label(
    Comparison = "Comparison"
  ) %>%
  tab_source_note(
    source_note = paste(
      "APC, annual percentage change;",
      "CI, confidence interval;",
      "ALS, amyotrophic lateral sclerosis;",
      "T2DM, type 2 diabetes mellitus.",
      "P-values assess differences in annual relative",
      "prevalence growth rates."
    )
  ) %>%
  gtsave(file.path(path_to_res,"epi_curve_test.html"))


