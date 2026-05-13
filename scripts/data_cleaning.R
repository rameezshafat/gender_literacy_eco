# =============================================================================
# data_cleaning.R
# Reads the raw NFHS-5 CSV, reshapes from long (indicator × state) to wide
# (state × variable), merges optional GDP data, constructs derived variables,
# and writes the analysis-ready dataset to output/.
#
# Run from the project root: source("scripts/data_cleaning.R")
# =============================================================================

library(tidyverse)
library(janitor)
library(readxl)

source("scripts/helpers.R")

# =============================================================================
# 1. Read raw NFHS-5 data
# =============================================================================
# The CSV has two merged header rows. We skip both and assign column names
# ourselves. Columns: sno | ind_code | category | indicator |
#                     urban | rural | total_nfhs5 | total_nfhs4 | state
nfhs_raw <- read_csv(
  "data/National Family Health Survey (NFHS-5) 2019-20.csv",
  col_names = c("sno", "ind_code", "category", "indicator",
                "urban", "rural", "total_nfhs5", "total_nfhs4", "state"),
  skip          = 2,
  show_col_types = FALSE
)

# =============================================================================
# 2. Basic cleaning
# =============================================================================
nfhs_clean <- nfhs_raw %>%
  # Remove rows where state is blank (continuation rows with no data)
  filter(!is.na(state), str_trim(state) != "") %>%
  mutate(
    state         = str_trim(state),
    # Normalise indicator code: "14." → "14"
    ind_code_num  = str_trim(str_remove_all(ind_code, "\\.")),
    # Numeric values: strip parentheses, replace "na"/"-" with NA
    total_nfhs5   = clean_numeric(total_nfhs5),
    urban         = clean_numeric(urban),
    rural         = clean_numeric(rural),
    total_nfhs4   = clean_numeric(total_nfhs4)
  ) %>%
  filter(!is.na(ind_code_num), ind_code_num != "")

# =============================================================================
# 3. Select the 25 key indicators
# =============================================================================
# Maps indicator number → clean variable name.
# Indicator numbers come from the NFHS-5 factsheet numbering.
key_indicators <- c(
  "1"   = "female_school_attend",   # Female pop 6+ who attended school (%)
  "7"   = "electricity",            # HH with electricity (%)
  "9"   = "improved_sanitation",    # HH with improved sanitation (%)
  "10"  = "clean_fuel",             # HH using clean cooking fuel (%)
  "14"  = "female_literacy",        # Women age 15-49 literate (%)  ← MAIN DV
  "15"  = "male_literacy",          # Men age 15-49 literate (%)
  "16"  = "women_schooling_10plus", # Women with 10+ years schooling (%)
  "17"  = "men_schooling_10plus",   # Men with 10+ years schooling (%)
  "18"  = "internet_women",         # Women ever used internet (%)
  "19"  = "internet_men",           # Men ever used internet (%)
  "20"  = "child_marriage",         # Women 20-24 married <18 (%)
  "22"  = "tfr",                    # Total fertility rate
  "23"  = "adolescent_pregnancy",   # Women 15-19 pregnant/mothers (%)
  "36"  = "unmet_fp_need",          # Total unmet FP need (%)
  "50"  = "institutional_births",   # Institutional births (%)
  "81"  = "child_stunting",         # Children under-5 stunted (%)
  "93"  = "anaemia_women",          # Anaemia, non-pregnant women (%)
  "115" = "women_hiv_knowledge",    # Women with comprehensive HIV knowledge (%)
  "119" = "women_decisions",        # Women in 3 household decisions (%)
  "120" = "women_paid_work",        # Women who worked and were paid cash (%)
  "121" = "women_own_property",     # Women owning house/land (%)
  "122" = "women_bank_account",     # Women with own bank account (%)
  "123" = "women_mobile",           # Women with own mobile phone (%)
  "124" = "hygienic_menstrual",     # Women 15-24: hygienic menstrual protection (%)
  "125" = "spousal_violence"        # Ever-married women with spousal violence (%)
)

nfhs_selected <- nfhs_clean %>%
  filter(ind_code_num %in% names(key_indicators)) %>%
  mutate(var_name = key_indicators[ind_code_num]) %>%
  select(state, var_name, total_nfhs5, urban, rural)

# =============================================================================
# 4. Pivot to wide format (one row per state/UT)
# =============================================================================
nfhs_wide <- nfhs_selected %>%
  select(state, var_name, total_nfhs5) %>%
  pivot_wider(
    names_from   = var_name,
    values_from  = total_nfhs5,
    values_fn    = first   # safety: take first if any accidental duplicates
  )

# =============================================================================
# 5. Construct derived variables
# =============================================================================
nfhs_analysis <- nfhs_wide %>%
  mutate(
    # Gender gaps (positive = male advantage)
    literacy_gap      = male_literacy - female_literacy,
    internet_gap      = internet_men  - internet_women,
    schooling_gap     = men_schooling_10plus - women_schooling_10plus,

    # Composite urbanization proxy: average of electricity, sanitation, clean fuel
    # These three indicators load heavily on the "physical infrastructure" dimension
    urbanization_index = (electricity + improved_sanitation + clean_fuel) / 3,

    # Composite empowerment index: decisions + bank account + mobile ownership
    empowerment_index  = (women_decisions + women_bank_account + women_mobile) / 3
  )

# =============================================================================
# 6. Separate national aggregate from state-level data
# =============================================================================
india_national <- nfhs_analysis %>% filter(state == "India")
nfhs_states    <- nfhs_analysis %>% filter(state != "India")

cat(sprintf("States/UTs in analysis dataset : %d\n", nrow(nfhs_states)))
cat(sprintf("Variables in analysis dataset  : %d\n", ncol(nfhs_states)))

# =============================================================================
# 7. Merge optional GDP data (state-level nominal GDP, Trillion INR)
# =============================================================================
# The .xls file is actually a CSV; read_csv handles it directly.
gdp_path <- "data/Indias GDP (Statewise).xls"

if (file.exists(gdp_path)) {
  gdp_raw <- tryCatch(
    read_csv(gdp_path, show_col_types = FALSE) %>%
      clean_names() %>%
      rename(state_match = state_ut, gdp_trillion_inr = nominal_gdp_trillion_inr) %>%
      select(state_match, gdp_trillion_inr) %>%
      mutate(state_match = str_trim(state_match)),
    error = function(e) {
      warning("Could not read GDP file: ", conditionMessage(e)); NULL
    }
  )

  if (!is.null(gdp_raw)) {
    # Harmonise state names between datasets
    gdp_raw <- gdp_raw %>%
      mutate(state_match = recode(state_match,
        "Madhya pradesh"     = "Madhya Pradesh",
        "Delhi"              = "NCT Delhi",
        "Jammu & kashmir"    = "Jammu & Kashmir",
        "Odisha"             = "Odisha",
        "Pondicherry"        = "Puducherry"
      ))
    nfhs_states <- nfhs_states %>%
      left_join(gdp_raw, by = c("state" = "state_match"))
    cat("GDP data merged.\n")
  }
}

# =============================================================================
# 8. Merge optional GOI Census literacy data (2001 & 2011)
# =============================================================================
goi_path <- "data/GOIliteracy.xlsx"

if (file.exists(goi_path)) {
  goi_raw <- tryCatch(
    read_excel(goi_path, sheet = 1, skip = 1) %>%
      clean_names() %>%
      filter(!is.na(country_states_union_territories_name)) %>%
      select(
        state_match           = country_states_union_territories_name,
        literacy_2001_total   = literacy_rate_persons_total_2001,
        literacy_2011_total   = literacy_rate_persons_total_2011
      ) %>%
      mutate(state_match = str_trim(state_match)),
    error = function(e) {
      warning("Could not read GOI literacy file: ", conditionMessage(e)); NULL
    }
  )

  if (!is.null(goi_raw)) {
    nfhs_states <- nfhs_states %>%
      left_join(goi_raw, by = c("state" = "state_match"))
    cat("GOI Census literacy data merged.\n")
  }
}

# =============================================================================
# 9. Final variable ordering and save
# =============================================================================
nfhs_states <- nfhs_states %>%
  select(
    state,
    # Dependent variables
    female_literacy, male_literacy, literacy_gap,
    women_schooling_10plus, men_schooling_10plus, schooling_gap,
    # Core regressors
    internet_women, internet_men, internet_gap,
    clean_fuel, electricity, improved_sanitation, urbanization_index,
    child_marriage, tfr, adolescent_pregnancy,
    # Empowerment indicators
    women_decisions, women_paid_work, women_own_property,
    women_bank_account, women_mobile, empowerment_index,
    # Health / social indicators
    spousal_violence, hygienic_menstrual, women_hiv_knowledge,
    unmet_fp_need, institutional_births, child_stunting, anaemia_women,
    # Optional merged variables (may not exist)
    any_of(c("gdp_trillion_inr", "literacy_2001_total", "literacy_2011_total"))
  )

dir.create("output", showWarnings = FALSE)
write_csv(nfhs_states,   "output/nfhs5_analysis_ready.csv")
write_csv(india_national,"output/india_national_level.csv")

cat("\nData cleaning complete.\n")
cat("Analysis-ready file  : output/nfhs5_analysis_ready.csv\n")
cat("National-level file  : output/india_national_level.csv\n")
