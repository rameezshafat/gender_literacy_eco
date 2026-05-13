# =============================================================================
# analysis.R
# Econometric analysis of determinants of female literacy and gender literacy
# gaps across Indian states using NFHS-5 (2019-20).
#
# Models estimated:
#   M1  Baseline OLS: female_literacy ~ internet + clean_fuel + child_marriage + tfr
#   M2  Extended:     + women_decisions + women_bank_account
#   M3  Full:         + spousal_violence + adolescent_pregnancy
#   M4  Alt DV:       women_schooling_10plus (same regressors as M2)
#   M5  Gender gap:   literacy_gap ~ internet_gap + clean_fuel + child_marriage + tfr + women_decisions
#
# All models use HC3 heteroskedasticity-robust standard errors (MacKinnon-White),
# appropriate for the small cross-sectional sample (n ≈ 36).
#
# Run from the project root: source("scripts/analysis.R")
# =============================================================================

library(tidyverse)
library(lmtest)
library(sandwich)
library(modelsummary)
library(car)
library(broom)

source("scripts/helpers.R")

# =============================================================================
# 0. Load data
# =============================================================================
df <- read_csv("output/nfhs5_analysis_ready.csv", show_col_types = FALSE)
cat(sprintf("Observations loaded: %d states/UTs\n", nrow(df)))

# =============================================================================
# 1. Descriptive Statistics
# =============================================================================
desc_vars <- c(
  "female_literacy", "male_literacy", "literacy_gap",
  "internet_women", "internet_men", "internet_gap",
  "clean_fuel", "child_marriage", "tfr",
  "adolescent_pregnancy", "women_decisions",
  "women_bank_account", "women_mobile",
  "spousal_violence", "women_schooling_10plus",
  "urbanization_index", "empowerment_index"
)

desc_stats <- df %>%
  select(all_of(desc_vars)) %>%
  pivot_longer(everything(), names_to = "variable") %>%
  group_by(variable) %>%
  summarise(
    N      = sum(!is.na(value)),
    Mean   = mean(value,               na.rm = TRUE),
    SD     = sd(value,                 na.rm = TRUE),
    Min    = min(value,                na.rm = TRUE),
    P25    = quantile(value, 0.25,     na.rm = TRUE),
    Median = median(value,             na.rm = TRUE),
    P75    = quantile(value, 0.75,     na.rm = TRUE),
    Max    = max(value,                na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Label = var_labels[variable],
    across(where(is.numeric), ~ round(., 2))
  ) %>%
  select(Label, N, Mean, SD, Min, P25, Median, P75, Max)

dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)
write_csv(desc_stats, "output/tables/descriptive_stats.csv")
cat("Descriptive statistics → output/tables/descriptive_stats.csv\n")

# =============================================================================
# 2. OLS Regression Models
# =============================================================================

# --- Model 1: Baseline (4 regressors) ----------------------------------------
# Replicates the conceptual model in the paper's methodology section.
# internet_women: digital access as human capital complement
# clean_fuel: urbanization/modernity proxy
# child_marriage: education barrier via early union
# tfr: high fertility competes with girls' schooling time
m1 <- lm(
  female_literacy ~ internet_women + clean_fuel + child_marriage + tfr,
  data = df
)

# --- Model 2: Extended with empowerment indicators (6 regressors) -------------
# women_decisions: intra-household bargaining power → investment in education
# women_bank_account: financial inclusion as marker of economic independence
m2 <- lm(
  female_literacy ~ internet_women + clean_fuel + child_marriage + tfr +
    women_decisions + women_bank_account,
  data = df
)

# --- Model 3: Full specification (8 regressors) --------------------------------
# spousal_violence: violence as direct barrier to school/work
# adolescent_pregnancy: teenage motherhood disrupts educational trajectories
m3 <- lm(
  female_literacy ~ internet_women + clean_fuel + child_marriage + tfr +
    women_decisions + women_bank_account +
    spousal_violence + adolescent_pregnancy,
  data = df
)

# --- Model 4: Alternative dependent variable – women with 10+ years schooling --
# Tests whether the same predictors explain higher educational attainment,
# not merely basic literacy (robustness to DV choice)
m4 <- lm(
  women_schooling_10plus ~ internet_women + clean_fuel + child_marriage + tfr +
    women_decisions + women_bank_account,
  data = df
)

# --- Model 5: Gender literacy gap as dependent variable -----------------------
# Shifts focus from absolute female literacy to the gap,
# capturing factors that specifically disadvantage women relative to men.
m5 <- lm(
  literacy_gap ~ internet_gap + clean_fuel + child_marriage + tfr +
    women_decisions,
  data = df
)

models <- list(
  "M1: Baseline"    = m1,
  "M2: Extended"    = m2,
  "M3: Full"        = m3,
  "M4: Schooling"   = m4,
  "M5: Gender Gap"  = m5
)

# =============================================================================
# 3. Coefficient table with HC3 robust standard errors
# =============================================================================
# coef_map gives readable labels; gof_map limits the goodness-of-fit rows
coef_map_main <- c(
  "(Intercept)"        = "Constant",
  "internet_women"     = "Women Internet Use (%)",
  "internet_gap"       = "Internet Gap (M−F, pp)",
  "clean_fuel"         = "Clean Fuel (%)",
  "child_marriage"     = "Child Marriage (%)",
  "tfr"                = "Total Fertility Rate",
  "women_decisions"    = "Women in HH Decisions (%)",
  "women_bank_account" = "Women Bank Account (%)",
  "spousal_violence"   = "Spousal Violence (%)",
  "adolescent_pregnancy" = "Adolescent Pregnancy (%)"
)

gof_rows <- tribble(
  ~term,                ~`M1: Baseline`, ~`M2: Extended`, ~`M3: Full`,
                        ~`M4: Schooling`, ~`M5: Gender Gap`,
  "Dep. Variable",
    "Female Literacy", "Female Literacy", "Female Literacy",
    "Schooling 10+",   "Literacy Gap"
)

modelsummary(
  models,
  vcov      = "HC3",
  stars     = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  coef_map  = coef_map_main,
  gof_map   = c("nobs", "r.squared", "adj.r.squared"),
  title     = "OLS Regressions: Determinants of Female Literacy (NFHS-5, 2019-20)",
  notes     = "HC3 heteroskedasticity-robust standard errors in parentheses. * p<0.1, ** p<0.05, *** p<0.01.",
  output    = "output/tables/regression_table.tex"
)

modelsummary(
  models,
  vcov      = "HC3",
  stars     = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  coef_map  = coef_map_main,
  gof_map   = c("nobs", "r.squared", "adj.r.squared"),
  output    = "output/tables/regression_table.docx"
)

cat("Regression tables → output/tables/regression_table.tex / .docx\n")

# =============================================================================
# 4. Diagnostic Tests
# =============================================================================

# --- 4a. Breusch-Pagan test for heteroskedasticity ---
# H0: homoskedastic errors. Rejection motivates use of robust SEs.
bp_results <- map_dfr(names(models[1:3]), function(nm) {
  bp <- bptest(models[[nm]])
  tibble(
    Model          = nm,
    BP_Statistic   = round(as.numeric(bp$statistic), 3),
    df             = as.integer(bp$parameter),
    p_value        = round(bp$p.value, 4),
    Heteroskedastic = ifelse(bp$p.value < 0.1, "Yes (reject H0)", "No")
  )
})
write_csv(bp_results, "output/tables/breusch_pagan_tests.csv")
cat("Breusch-Pagan tests → output/tables/breusch_pagan_tests.csv\n")
print(bp_results)

# --- 4b. VIF for multicollinearity (Models 2 and 3) ---
vif_m2 <- vif(m2)
vif_m3 <- vif(m3)

vif_table <- bind_rows(
  tibble(Model = "M2: Extended", Variable = names(vif_m2), VIF = round(vif_m2, 2)),
  tibble(Model = "M3: Full",     Variable = names(vif_m3), VIF = round(vif_m3, 2))
)
write_csv(vif_table, "output/tables/vif_multicollinearity.csv")
cat("VIF table → output/tables/vif_multicollinearity.csv\n")
print(vif_table)

# --- 4c. Ramsey RESET test for functional form misspecification ---
reset_results <- map_dfr(names(models[1:3]), function(nm) {
  rst <- resettest(models[[nm]], power = 2:3, type = "fitted")
  tibble(
    Model       = nm,
    F_statistic = round(as.numeric(rst$statistic), 3),
    p_value     = round(rst$p.value, 4),
    Misspec     = ifelse(rst$p.value < 0.1, "Possible", "None detected")
  )
})
write_csv(reset_results, "output/tables/reset_tests.csv")
cat("RESET tests → output/tables/reset_tests.csv\n")
print(reset_results)

# =============================================================================
# 5. Robustness: Leverage / Influence analysis
# =============================================================================
influence_m2 <- augment(m2) %>%
  mutate(
    state       = df$state[!is.na(df$female_literacy) &
                             !is.na(df$internet_women) &
                             !is.na(df$clean_fuel) &
                             !is.na(df$child_marriage) &
                             !is.na(df$tfr) &
                             !is.na(df$women_decisions) &
                             !is.na(df$women_bank_account)],
    cooks_d_flag = .cooksd > 4 / nrow(.)
  ) %>%
  select(state, .fitted, .resid, .hat, .cooksd, cooks_d_flag) %>%
  arrange(desc(.cooksd))

write_csv(influence_m2, "output/tables/influence_diagnostics.csv")
cat("Influence diagnostics → output/tables/influence_diagnostics.csv\n")

# =============================================================================
# 6. Robustness: Leave-one-out check for influential states
# =============================================================================
influential_states <- influence_m2 %>%
  filter(cooks_d_flag) %>%
  pull(state)

cat("\nStates flagged as high influence (Cook's D > 4/n):\n")
cat(paste(influential_states, collapse = ", "), "\n")

if (length(influential_states) > 0) {
  df_trimmed <- df %>% filter(!state %in% influential_states)
  m2_robust <- lm(
    female_literacy ~ internet_women + clean_fuel + child_marriage + tfr +
      women_decisions + women_bank_account,
    data = df_trimmed
  )

  modelsummary(
    list("M2: Full sample" = m2, "M2: Trimmed" = m2_robust),
    vcov     = "HC3",
    stars    = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
    coef_map = coef_map_main,
    gof_map  = c("nobs", "r.squared", "adj.r.squared"),
    title    = "Robustness Check: Leave-One-Out for High-Influence States",
    notes    = paste("States excluded from 'Trimmed':",
                     paste(influential_states, collapse = "; ")),
    output   = "output/tables/robustness_loo.tex"
  )
  cat("Leave-one-out table → output/tables/robustness_loo.tex\n")
}

# =============================================================================
# 7. Save tidy model summaries for the R notebook
# =============================================================================
tidy_models <- map_dfr(names(models), function(nm) {
  tidy(models[[nm]], conf.int = TRUE) %>%
    mutate(
      model = nm,
      robust_se = sqrt(diag(vcovHC(models[[nm]], type = "HC3")))
    )
}, .id = NULL)

write_csv(tidy_models, "output/tables/tidy_model_coefficients.csv")
cat("Tidy coefficients → output/tables/tidy_model_coefficients.csv\n")

cat("\nAnalysis complete.\n")
