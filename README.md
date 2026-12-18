# A randomised trial of feedback emails to improve transparency, inclusivity, and support for Open Science in “Best Paper” awards

Data and code for the manuscript:

> Purgar M, et al. *Prodding "Best Paper" award administrators towards transparency: results of a randomised email intervention.* [Journal / preprint, year, DOI — to add when available]

Preregistered protocol: https://doi.org/10.17605/OSF.IO/EUYPK

---

## This repository uses de-identified data

To protect the anonymity of the awards and the organisations that administer them, **all identifying information has been removed from the shared dataset**. This includes award names, awarding body names (societies, journals, publishers), award description text and quoted phrasing, web links, free-text comments, and the names of data extractors and checkers.

Because of this, the scripts here start from de-identified files and **not** from the raw data. The steps that needed identifying information were run privately and are not part of this repository:

1. **Data processing.** This step matched award records between the original study and the follow-up using award names (exact and fuzzy string matching), excluded inactive awards, applied manual corrections to the original-study coding, and built the long-format dataset with one row per award per timepoint (185 active awards × 2 timepoints = 370 rows).
2. **De-identification.** This step created the files in `data_public/`. Results that depend on the award description text were computed from the full text **before** it was removed, and only those results are shared:
   - **Word counts.** The number of words in each award description, and whether a description was available.
   - **Word stems.** Each description was tokenised, stopwords were removed, and the remaining words were stemmed (SnowballC, English). Only mentions of the 17 pre-specified word stems used in the text analysis are kept. The full text is not shared.
   - **Awarding bodies.** Society, journal and publisher/other names were replaced with arbitrary codes (e.g. `society_012`). This keeps the counts of awards per body type and of unique bodies unchanged.

With these files, the scripts reproduce all results reported in the manuscript that do not themselves list identifying information (see the table below).

---

## Repository structure

```
README.md
analysis.R                          Main analysis, mixed models, sensitivity checks, Table 1
descriptive stats and figures.R     Descriptive statistics, Fig 1, Fig 2, S1 Fig
data_public/
    combined_df_public.rds / .csv   Coded award characteristics (long format)
    word_counts_public.rds / .csv   Word count per award description
    tokens_public.rds / .csv        Mentions of the 17 pre-specified word stems
    bodies_public.rds / .csv        Awarding body type (names replaced by codes)
```

The scripts create these output folders when they run: `models/`, `figures/` and `outputs/`.

---

## Data dictionary

All files use the same identifiers:

| Column | Description |
|---|---|
| `record_nr` | Award ID (random intercept in the models). Not linked to any award name in this repository. |
| `group` | Group × timepoint. `wolf` = control, `bear` = intervention (blinded labels used during data collection), e.g. `wolf-before`, `bear-after`. |
| `time` | `before` = original study; `after` = follow-up after the email intervention. |

### `combined_df_public` (370 rows: 185 awards × 2 timepoints)

| Column | Values |
|---|---|
| `Target career stage of eligible applicants` | Career stage targeted by the award |
| `Flexibility of the eligibility criteria` | yes / no / not available / not applicable |
| `Inclusivity statement` | yes / no / not available |
| `Assessor transparency` | yes / no / not available |
| `Process transparency` | yes / no / not available |
| `Feedback availability` | yes / no / not available |
| `Criteria transparency` | yes / no / not available |
| `Valuing Open Science` | yes / no / not available |
| `Self-nomination allowed` | yes / no / not available |
| `Letter required` | yes / no / not available |
| `Award impact metrics mentioned` | yes / no / not available |
| `Award impact metrics only` | yes / no / not available |
| `Award contact provided` | yes / no / not available |
| `Award integrity mentioned` | yes / no / not available (reported as "Conflict-of-interest handling") |
| `Award cash` | yes / no / not available |
| `Award cash max USD per person` | Maximum cash prize per person, in USD |

"Not available" means no award description could be located at that timepoint. "Not applicable" means the characteristic did not apply to that award (e.g. no time-based eligibility limit). Detailed definitions of every variable are in the preregistered protocol.

### `word_counts_public` (370 rows)

| Column | Description |
|---|---|
| `word_count` | Number of words in the award description (`str_count(text, "\\w+")`) |
| `has_description` | `TRUE` if a description was available at that timepoint |

### `tokens_public` (one row per mention)

| Column | Description |
|---|---|
| `word` | Stem of one of the pre-specified words: best, outstand, origin, impact, excel, signific, merit, novel, innov, creativ, rigor, rigour, replic, trust, transparen, robust, reproduc, reliab. The script merges `rigor` and `rigour` into one stem, giving 17. |

### `bodies_public` (185 rows, one per award)

| Column | Description |
|---|---|
| `Full name of the awarding society` | Coded ID, or `NA` if no society |
| `Full name of the awarding journal` | Coded ID, or `NA` if no journal |
| `Full name of the awarding publisher/other body` | Coded ID, or `NA` if no publisher/other body |

An award can have more than one type of awarding body.

---

## How to run

1. Clone or download this repository and open it as an RStudio project, or set the working directory to the repository folder. The `here` package finds files relative to the project root.
2. Install the required packages:
   ```r
   install.packages(c("here", "tidyverse", "readxl", "writexl", "gt",
                      "glmmTMB", "SnowballC", "tidytext", "patchwork"))
   ```
   `glmmTMB` must be version 1.1.10 or later (for the `priors` argument). If you get a TMB version mismatch warning, reinstall it from source with `install.packages("glmmTMB", type = "source")`.
3. Run the scripts. They are independent of each other and can be run in either order:
   ```r
   source("analysis.R")
   source("descriptive stats and figures.R")
   ```

The bootstrap confidence intervals use `set.seed(2026)`, so results are reproducible.

---

## Where each manuscript result comes from

| Manuscript item | Script | Output |
|---|---|---|
| Table 1 | `analysis.R` | `models/Table1.docx`, `models/Table1.xlsx` |
| Fig 1 (award characteristics) | `descriptive stats and figures.R` | `figures/transparency_comparison_characteristics3.png` |
| Fig 2 (assessment criteria) | `descriptive stats and figures.R` | `figures/transparency_comparison_criteria3.png` |
| S1 Fig (word frequencies) | `descriptive stats and figures.R` | `figures/word_frequency_AB.png` |
| S2 Table (model diagnostics) | `analysis.R` | `models/BP_awards_reml_fit_checks.xlsx` (A), `models/BP_awards_reml_pred_vs_obs.xlsx` (B) |
| S3 Table (interaction estimates) | `analysis.R` | `models/BP_awards_reml_interaction.xlsx` |
| S4 Table (prior sensitivity) | `analysis.R` | `models/BP_awards_reml_prior_sensitivity.xlsx` |
| S5 Table (within-group changes) | `analysis.R` | `models/BP_awards_mcnemar.xlsx` |
| S8 Table (awarding body types) | `descriptive stats and figures.R` | Printed to console (Part A) |
| S9 Table (response counts) | both | `models/BP_awards_response_summary_manuscript.xlsx`, `outputs/S9_Table.xlsx` |
| Word counts, career stage, cash prizes, eligibility and inclusivity summaries reported in the text | `descriptive stats and figures.R` | Printed to console (Parts C–D) |

**Not reproduced from this repository:** S1 Table (email template), S6 Table (coding corrections), S7 Table (inactive awards) and S10 Table (responses to intervention emails). These were compiled from the identifiable data or from email correspondence.

---

## Contact

Marija Purgar, University of Alberta: purgarfi@ualberta.ca

## Licence

CC BY 4.0
