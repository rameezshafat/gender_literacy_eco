# =============================================================================
# helpers.R
# Shared utility functions for the gender literacy analysis
# =============================================================================

library(ggplot2)
library(stringr)
library(dplyr)

# -----------------------------------------------------------------------------
# clean_numeric()
# Strips parentheses (NFHS data marks small-sample cells as "(value)"),
# converts "na" / "-" / blank strings to NA, and coerces to numeric.
# -----------------------------------------------------------------------------
clean_numeric <- function(x) {
  x <- as.character(x)
  x <- str_remove_all(x, "[\\(\\)]")
  x <- str_trim(x)
  x[x %in% c("na", "NA", "n.a.", "n/a", "-", "")] <- NA
  suppressWarnings(as.numeric(x))
}

# -----------------------------------------------------------------------------
# theme_paper()
# Minimal ggplot2 theme consistent with publication-quality output.
# -----------------------------------------------------------------------------
theme_paper <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor  = element_blank(),
      panel.grid.major  = element_line(color = "grey90", linewidth = 0.4),
      plot.title        = element_text(face = "bold", size = base_size + 1,
                                       margin = margin(b = 4)),
      plot.subtitle     = element_text(color = "grey45", size = base_size - 1,
                                       margin = margin(b = 8)),
      plot.caption      = element_text(color = "grey55", size = base_size - 2,
                                       hjust = 0),
      axis.title        = element_text(size = base_size - 1),
      axis.text         = element_text(size = base_size - 2),
      legend.position   = "bottom",
      legend.title      = element_text(size = base_size - 1),
      strip.text        = element_text(face = "bold", size = base_size - 1)
    )
}

# -----------------------------------------------------------------------------
# sig_stars()
# Returns significance stars for a p-value vector.
# -----------------------------------------------------------------------------
sig_stars <- function(p) {
  case_when(
    p < 0.01 ~ "***",
    p < 0.05 ~ "**",
    p < 0.10 ~ "*",
    TRUE     ~ ""
  )
}

# -----------------------------------------------------------------------------
# var_labels
# Named vector mapping analysis variable names to readable labels for tables.
# -----------------------------------------------------------------------------
var_labels <- c(
  female_literacy       = "Female Literacy Rate (%)",
  male_literacy         = "Male Literacy Rate (%)",
  literacy_gap          = "Literacy Gap (M − F, pp)",
  internet_women        = "Women Internet Use (%)",
  internet_men          = "Men Internet Use (%)",
  internet_gap          = "Internet Gap (M − F, pp)",
  clean_fuel            = "Clean Fuel for Cooking (%)",
  electricity           = "Electricity Access (%)",
  improved_sanitation   = "Improved Sanitation (%)",
  child_marriage        = "Child Marriage, Women 20-24 (%)",
  tfr                   = "Total Fertility Rate",
  adolescent_pregnancy  = "Adolescent Pregnancy/Motherhood (%)",
  women_decisions       = "Women in 3 Household Decisions (%)",
  women_paid_work       = "Women with Paid Cash Work (%)",
  women_own_property    = "Women Owning House/Land (%)",
  women_bank_account    = "Women with Bank Account (%)",
  women_mobile          = "Women with Mobile Phone (%)",
  spousal_violence      = "Spousal Violence, Ever-Married (%)",
  hygienic_menstrual    = "Hygienic Menstrual Protection (%)",
  women_schooling_10plus = "Women: 10+ Years Schooling (%)",
  men_schooling_10plus  = "Men: 10+ Years Schooling (%)",
  schooling_gap         = "Schooling Gap (M − F, pp)",
  unmet_fp_need         = "Unmet Family Planning Need (%)",
  institutional_births  = "Institutional Births (%)",
  child_stunting        = "Child Stunting Under-5 (%)",
  anaemia_women         = "Anaemia, Non-Pregnant Women (%)",
  women_hiv_knowledge   = "Women: HIV/AIDS Knowledge (%)",
  urbanization_index    = "Urbanization Index (composite)",
  empowerment_index     = "Empowerment Index (composite)"
)
