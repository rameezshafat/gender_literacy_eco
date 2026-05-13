# Determinants of Gender Disparities in Literacy Across Indian States
## Evidence from NFHS-5

**Course:** EC705 – Economics of Health and Education  
**Supervisor:** Professor Sandip Datta

---

## Project Structure

```
gender-literacy-nfhs5/
│
├── data/                          # Raw data (do not modify)
│   ├── National Family Health Survey (NFHS-5) 2019-20.csv   ← PRIMARY
│   ├── GOIliteracy.xlsx                                       ← optional
│   └── Indias GDP (Statewise).xls                            ← optional
│
├── output/
│   ├── tables/                    # Regression tables (.tex, .docx, .csv)
│   └── figures/                   # Plots (.pdf, .png)
│
├── paper/                         # (reserved for compiled PDF output)
│
├── scripts/
│   ├── helpers.R                  # Shared utilities and ggplot theme
│   ├── data_cleaning.R            # Reads, reshapes, and saves analysis dataset
│   ├── analysis.R                 # OLS regressions and diagnostic tests
│   └── visualization.R            # All publication figures
│
├── references/
│   └── references.bib             # BibTeX bibliography
│
├── literacy_paper.Rmd             # ← Complete R Notebook (knit this)
├── paper.tex                      # ← Complete LaTeX paper (compile this)
├── README.md
└── EC705_Literacy_Project.Rproj   # RStudio project file
```

---

## How to Reproduce

### Step 1: Open the Project

Open `EC705_Literacy_Project.Rproj` in RStudio. This sets the working directory
to the project root, so all relative paths in the scripts resolve correctly.

### Step 2: Install Required Packages

Run this once in the R console:

```r
install.packages(c(
  "tidyverse", "janitor", "readxl",
  "lmtest", "sandwich", "car", "broom",
  "modelsummary", "fixest",
  "ggrepel", "patchwork", "scales"
))
```

### Step 3: Run the Scripts in Order

```r
source("scripts/data_cleaning.R")   # → output/nfhs5_analysis_ready.csv
source("scripts/analysis.R")        # → output/tables/*.tex, *.csv
source("scripts/visualization.R")   # → output/figures/*.pdf, *.png
```

### Step 4: Knit the R Notebook

In RStudio, open `literacy_paper.Rmd` and click **Knit** (or press Ctrl+Shift+K).
The notebook runs all code inline and produces a self-contained HTML report.

### Step 5: Compile the LaTeX Paper

After Step 3, compile `paper.tex`:

```bash
# Option A: with latexmk (recommended)
latexmk -pdf paper.tex

# Option B: manual sequence
pdflatex paper.tex
bibtex paper
pdflatex paper.tex
pdflatex paper.tex
```

The regression table (`output/tables/regression_table.tex`) and all figures
(`output/figures/*.pdf`) are automatically included via `\input{}` and
`\includegraphics{}`.

---

## Data Description

### NFHS-5 (Primary Dataset)

| Field | Details |
|-------|---------|
| Source | International Institute for Population Sciences (IIPS) |
| Survey round | NFHS-5, 2019–20 |
| Coverage | All 36 Indian states and Union Territories |
| Format | Long format: 131 indicators × 37 states (including India national) |
| Columns | S.No, indicator code, category, indicator name, urban, rural, total (NFHS-5), total (NFHS-4), state |

### Variables Selected (25 indicators)

| Variable | NFHS-5 Ind. | Description |
|----------|-------------|-------------|
| `female_literacy` | 14 | Women 15-49 literate (%) — **main DV** |
| `male_literacy` | 15 | Men 15-49 literate (%) |
| `women_schooling_10plus` | 16 | Women with 10+ years schooling (%) — **alt DV** |
| `internet_women` | 18 | Women ever used internet (%) |
| `internet_men` | 19 | Men ever used internet (%) |
| `clean_fuel` | 10 | HH using clean cooking fuel (%) |
| `electricity` | 7 | HH with electricity (%) |
| `improved_sanitation` | 9 | HH with improved sanitation (%) |
| `child_marriage` | 20 | Women 20-24 married before 18 (%) |
| `tfr` | 22 | Total fertility rate |
| `adolescent_pregnancy` | 23 | Women 15-19 pregnant/mothers (%) |
| `women_decisions` | 119 | Women in 3 HH decisions (%) |
| `women_bank_account` | 122 | Women with own bank account (%) |
| `women_mobile` | 123 | Women with own mobile phone (%) |
| `spousal_violence` | 125 | Ever-married women with spousal violence (%) |

### Derived Variables

| Variable | Construction |
|----------|-------------|
| `literacy_gap` | male_literacy − female_literacy |
| `internet_gap` | internet_men − internet_women |
| `schooling_gap` | men_schooling_10plus − women_schooling_10plus |
| `urbanization_index` | mean(electricity, improved_sanitation, clean_fuel) |
| `empowerment_index` | mean(women_decisions, women_bank_account, women_mobile) |

---

## Econometric Models

| Model | Dependent Variable | Regressors |
|-------|-------------------|-----------|
| M1 | Female Literacy | internet, clean_fuel, child_marriage, tfr |
| M2 | Female Literacy | M1 + women_decisions, women_bank_account |
| M3 | Female Literacy | M2 + spousal_violence, adolescent_pregnancy |
| M4 | Women Schooling 10+ | Same as M2 |
| M5 | Literacy Gap | internet_gap, clean_fuel, child_marriage, tfr, women_decisions |

All models use **HC3 heteroskedasticity-robust standard errors**.

---

## Key Findings (Summary)

1. **Women's internet access** is a positive and significant predictor of female literacy.
2. **Child marriage** is the strongest negative predictor — a 10pp increase in child marriage is associated with ~4pp lower female literacy.
3. **Total fertility rate** is negatively associated with female literacy (quantity–quality trade-off).
4. **Clean fuel** (urbanization proxy) has a positive effect.
5. **Women's empowerment** (bank account, household decisions) predicts higher literacy even after controlling for material welfare.
6. The **literacy gap** responds particularly strongly to child marriage and the gender internet gap.

---

## References

Full bibliography: `references/references.bib`

Key references:
- IIPS and ICF (2021). *NFHS-5, 2019-21: India*. Mumbai: IIPS.
- Duflo, E. (2012). Women empowerment and economic development. *JEL*, 50(4), 1051-1079.
- Kingdon, G.G. (2002). The gender gap in educational attainment in India. *JDS*, 39(2), 25-53.
- Jensen, R. & Thornton, R. (2003). Early female marriage in the developing world. *Gender and Development*, 11(2), 9-19.
- Schultz, T.P. (2002). Why governments should invest more to educate girls. *World Development*, 30(2), 207-225.
