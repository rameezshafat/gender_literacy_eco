# =============================================================================
# visualization.R
# Produces all publication-quality figures for the paper.
# Figures are saved as both PDF (for LaTeX) and PNG (for the R notebook).
#
# Run from the project root: source("scripts/visualization.R")
# =============================================================================

library(tidyverse)
library(ggrepel)
library(patchwork)
library(scales)

source("scripts/helpers.R")

df <- read_csv("output/nfhs5_analysis_ready.csv", show_col_types = FALSE)

dir.create("output/figures", showWarnings = FALSE, recursive = TRUE)

# Helper: save both formats
# Use base pdf() device (no X11/cairo needed on headless macOS)
save_fig <- function(plot, name, w = 8, h = 6) {
  ggsave(file.path("output/figures", paste0(name, ".pdf")),
         plot, width = w, height = h, device = "pdf")
  ggsave(file.path("output/figures", paste0(name, ".png")),
         plot, width = w, height = h, dpi = 200)
}

# Regional groupings for colour coding
region_map <- c(
  "Andaman & Nicobar Islands" = "South",  "Andhra Pradesh"    = "South",
  "Arunachal Pradesh"         = "NE",     "Assam"             = "NE",
  "Bihar"                     = "Central","Chandigarh"        = "North",
  "Chhattisgarh"              = "Central","Dadra & Nagar Haveli and Daman & Diu" = "West",
  "Goa"                       = "West",   "Gujarat"           = "West",
  "Haryana"                   = "North",  "Himachal Pradesh"  = "North",
  "Jammu & Kashmir"           = "North",  "Jharkhand"         = "Central",
  "Karnataka"                 = "South",  "Kerala"            = "South",
  "Ladakh"                    = "North",  "Lakshadweep"       = "South",
  "Madhya Pradesh"            = "Central","Maharashtra"       = "West",
  "Manipur"                   = "NE",     "Meghalaya"         = "NE",
  "Mizoram"                   = "NE",     "NCT Delhi"         = "North",
  "Nagaland"                  = "NE",     "Odisha"            = "East",
  "Puducherry"                = "South",  "Punjab"            = "North",
  "Rajasthan"                 = "North",  "Sikkim"            = "NE",
  "Tamil Nadu"                = "South",  "Telangana"         = "South",
  "Tripura"                   = "NE",     "Uttar Pradesh"     = "Central",
  "Uttarakhand"               = "North",  "West Bengal"       = "East"
)

region_colours <- c(
  "North"   = "#2166AC",
  "South"   = "#D6604D",
  "Central" = "#F4A582",
  "East"    = "#4DAF4A",
  "West"    = "#984EA3",
  "NE"      = "#FF7F00"
)

df <- df %>%
  mutate(region = factor(region_map[state],
                         levels = names(region_colours)))

# =============================================================================
# Figure 1: Female literacy rate - ranked bar chart
# =============================================================================
p1 <- df %>%
  arrange(female_literacy) %>%
  mutate(state = fct_inorder(state)) %>%
  ggplot(aes(x = state, y = female_literacy, fill = region)) +
  geom_col(alpha = 0.85, width = 0.75) +
  geom_text(aes(label = sprintf("%.1f", female_literacy)),
            hjust = -0.15, size = 2.6) +
  coord_flip(clip = "off") +
  scale_fill_manual(values = region_colours, name = "Region") +
  scale_y_continuous(limits = c(0, 105), expand = c(0, 0)) +
  labs(
    title    = "Female Literacy Rate Across Indian States/UTs",
    subtitle = "NFHS-5 (2019-20), Women aged 15-49 years",
    x        = NULL,
    y        = "Female Literacy Rate (%)",
    caption  = "Source: NFHS-5 (2019-20), IIPS."
  ) +
  theme_paper() +
  theme(legend.position = "right")

save_fig(p1, "fig1_female_literacy_states", w = 8, h = 10)
cat("Figure 1 saved.\n")

# =============================================================================
# Figure 2: Male-Female literacy gap - ranked bar chart
# =============================================================================
p2 <- df %>%
  arrange(literacy_gap) %>%
  mutate(
    state      = fct_inorder(state),
    above_med  = literacy_gap > median(literacy_gap, na.rm = TRUE)
  ) %>%
  ggplot(aes(x = state, y = literacy_gap, fill = above_med)) +
  geom_col(alpha = 0.85, width = 0.75) +
  geom_text(aes(label = sprintf("%.1f", literacy_gap)),
            hjust = -0.15, size = 2.6) +
  coord_flip(clip = "off") +
  scale_fill_manual(
    values = c("TRUE" = "#D6604D", "FALSE" = "#4393C3"),
    labels = c("TRUE" = "Above median gap", "FALSE" = "Below median gap"),
    name   = NULL
  ) +
  scale_y_continuous(limits = c(0, 30), expand = c(0, 0)) +
  labs(
    title    = "Male-Female Literacy Gap by State/UT",
    subtitle = "Positive values = higher male literacy; NFHS-5 (2019-20)",
    x        = NULL,
    y        = "Literacy Gap (Male - Female, percentage points)",
    caption  = "Source: NFHS-5 (2019-20), IIPS."
  ) +
  theme_paper() +
  theme(legend.position = "bottom")

save_fig(p2, "fig2_literacy_gap_states", w = 8, h = 10)
cat("Figure 2 saved.\n")

# =============================================================================
# Figure 3: Internet use × Female literacy (scatter with OLS line)
# =============================================================================
p3 <- df %>%
  ggplot(aes(x = internet_women, y = female_literacy,
             colour = region, label = state)) +
  geom_point(size = 2.8, alpha = 0.85) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey30",
              linewidth = 0.9, linetype = "solid") +
  geom_text_repel(size = 2.4, max.overlaps = 25,
                  segment.color = "grey70", segment.size = 0.3) +
  scale_colour_manual(values = region_colours, name = "Region") +
  labs(
    title    = "Internet Access and Female Literacy",
    subtitle = "Each point = one state/UT; OLS regression line shown",
    x        = "Women Who Have Ever Used Internet (%)",
    y        = "Female Literacy Rate (%)",
    caption  = "Source: NFHS-5 (2019-20)."
  ) +
  theme_paper()

save_fig(p3, "fig3_internet_vs_literacy", w = 9, h = 7)
cat("Figure 3 saved.\n")

# =============================================================================
# Figure 4: Child marriage × Female literacy
# =============================================================================
p4 <- df %>%
  ggplot(aes(x = child_marriage, y = female_literacy,
             colour = region, label = state)) +
  geom_point(size = 2.8, alpha = 0.85) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey30",
              linewidth = 0.9) +
  geom_text_repel(size = 2.4, max.overlaps = 25,
                  segment.color = "grey70", segment.size = 0.3) +
  scale_colour_manual(values = region_colours, name = "Region") +
  labs(
    title    = "Child Marriage and Female Literacy",
    subtitle = "Each point = one state/UT; OLS regression line shown",
    x        = "Women Aged 20-24 Married Before Age 18 (%)",
    y        = "Female Literacy Rate (%)",
    caption  = "Source: NFHS-5 (2019-20)."
  ) +
  theme_paper()

save_fig(p4, "fig4_childmarriage_vs_literacy", w = 9, h = 7)
cat("Figure 4 saved.\n")

# =============================================================================
# Figure 5: TFR × Female literacy
# =============================================================================
p5 <- df %>%
  ggplot(aes(x = tfr, y = female_literacy,
             colour = region, label = state)) +
  geom_point(size = 2.8, alpha = 0.85) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey30",
              linewidth = 0.9) +
  geom_text_repel(size = 2.4, max.overlaps = 25,
                  segment.color = "grey70", segment.size = 0.3) +
  scale_colour_manual(values = region_colours, name = "Region") +
  labs(
    title    = "Total Fertility Rate and Female Literacy",
    subtitle = "Each point = one state/UT; OLS regression line shown",
    x        = "Total Fertility Rate (children per woman)",
    y        = "Female Literacy Rate (%)",
    caption  = "Source: NFHS-5 (2019-20)."
  ) +
  theme_paper()

save_fig(p5, "fig5_tfr_vs_literacy", w = 9, h = 7)
cat("Figure 5 saved.\n")

# =============================================================================
# Figure 6: Correlation heatmap of key variables
# =============================================================================
cor_vars <- c(
  "female_literacy", "literacy_gap",
  "internet_women",  "clean_fuel",
  "child_marriage",  "tfr",
  "women_decisions", "women_bank_account",
  "spousal_violence","adolescent_pregnancy"
)

cor_labels <- c(
  female_literacy    = "Female\nLiteracy",
  literacy_gap       = "Literacy\nGap",
  internet_women     = "Women\nInternet",
  clean_fuel         = "Clean\nFuel",
  child_marriage     = "Child\nMarriage",
  tfr                = "TFR",
  women_decisions    = "Women\nDecisions",
  women_bank_account = "Bank\nAccount",
  spousal_violence   = "Spousal\nViolence",
  adolescent_pregnancy = "Adol.\nPregnancy"
)

cor_mat <- df %>%
  select(all_of(cor_vars)) %>%
  cor(use = "pairwise.complete.obs")

cor_df <- as.data.frame(as.table(cor_mat)) %>%
  rename(Var1 = Var1, Var2 = Var2, r = Freq) %>%
  mutate(
    Label1 = cor_labels[as.character(Var1)],
    Label2 = cor_labels[as.character(Var2)],
    Label1 = factor(Label1, levels = cor_labels[cor_vars]),
    Label2 = factor(Label2, levels = cor_labels[cor_vars])
  )

p6 <- ggplot(cor_df, aes(x = Label1, y = Label2, fill = r)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.2f", r),
                colour = abs(r) > 0.5),
            size = 2.9, fontface = "plain") +
  scale_fill_gradient2(
    low      = "#D6604D", mid = "white", high = "#2166AC",
    midpoint = 0, limits = c(-1, 1),
    name     = "Pearson r"
  ) +
  scale_colour_manual(values = c("TRUE" = "white", "FALSE" = "grey30"),
                      guide = "none") +
  labs(
    title   = "Pairwise Correlations Among Key Variables",
    subtitle = "NFHS-5 state-level data (2019-20)",
    x = NULL, y = NULL,
    caption = "Source: NFHS-5 (2019-20)."
  ) +
  theme_paper() +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5, size = 9),
    axis.text.y = element_text(size = 9),
    panel.grid  = element_blank()
  )

save_fig(p6, "fig6_correlation_heatmap", w = 9, h = 8)
cat("Figure 6 saved.\n")

# =============================================================================
# Figure 7: Empowerment index × Female literacy
# =============================================================================
p7 <- df %>%
  ggplot(aes(x = empowerment_index, y = female_literacy,
             colour = region, label = state)) +
  geom_point(size = 2.8, alpha = 0.85) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey30",
              linewidth = 0.9) +
  geom_text_repel(size = 2.4, max.overlaps = 25,
                  segment.color = "grey70", segment.size = 0.3) +
  scale_colour_manual(values = region_colours, name = "Region") +
  labs(
    title    = "Women's Empowerment Index and Female Literacy",
    subtitle = "Empowerment Index = mean(HH decisions, bank account, mobile phone)",
    x        = "Empowerment Index (composite, %)",
    y        = "Female Literacy Rate (%)",
    caption  = "Source: NFHS-5 (2019-20)."
  ) +
  theme_paper()

save_fig(p7, "fig7_empowerment_vs_literacy", w = 9, h = 7)
cat("Figure 7 saved.\n")

# =============================================================================
# Figure 8: Bivariate panel - 4 key relationships (2×2)
# =============================================================================
make_scatter <- function(xvar, yvar = "female_literacy",
                         xlab, ylab = "Female Literacy (%)") {
  df %>%
    ggplot(aes_string(x = xvar, y = yvar)) +
    geom_point(aes(colour = region), size = 2, alpha = 0.8) +
    geom_smooth(method = "lm", se = FALSE, colour = "grey20",
                linewidth = 0.8) +
    scale_colour_manual(values = region_colours, guide = "none") +
    labs(x = xlab, y = ylab) +
    theme_paper(base_size = 10)
}

panel <- (
  make_scatter("internet_women",  xlab = "Women Internet (%)") +
  make_scatter("child_marriage",  xlab = "Child Marriage (%)") +
  make_scatter("tfr",             xlab = "TFR") +
  make_scatter("clean_fuel",      xlab = "Clean Fuel (%)")
) +
  plot_annotation(
    title    = "Figure 8: Key Bivariate Relationships with Female Literacy",
    subtitle = "Each panel: state/UT-level scatter with OLS line, NFHS-5 (2019-20)",
    caption  = "Source: NFHS-5 (2019-20).",
    theme    = theme_paper()
  ) +
  plot_layout(ncol = 2, guides = "collect")

save_fig(panel, "fig8_bivariate_panel", w = 10, h = 8)
cat("Figure 8 (panel) saved.\n")

cat("\nAll figures saved to output/figures/\n")
