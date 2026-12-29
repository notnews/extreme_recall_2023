# Extreme Recall: Which Politicians Come to Mind?

Replication materials for Gaurav Sood and Daniel Weitzel, *"Extreme Recall: Which Politicians Come to Mind?"* (*Journal of Elections, Public Opinion and Parties*, 2025).

## Repository layout

- **`data/`** — Study 1 (MTurk) survey data (`data/turk/`), Study 2 (Lucid, January 2023) survey data (`data/lucid/`), politician crosswalks and attributes (`data/politicians/`), DIME CFscores (`data/cf_scores/`), and Kim et al. media coverage files (`data/kim_et_al/`).
- **`scripts/`** — R scripts for data preparation and estimation:
  - `00_survey_df_clean.R` — clean and code Study 2 (Lucid) open-ended, closed-ended, issue, and state-politician responses.
  - `01_results_w1.R` — Study 1 (MTurk) main text figures and tables.
  - `02_results_w2.R` — Study 2 (Lucid) main text figures and tables (sources `00_survey_df_clean.R`).
  - `03_si.R` — Supporting Information figures and tables.
- **`figures/`** — Rendered figures.
- **`ms/`** — Manuscript (`ms/recall.pdf`).
- **`admin/`** — IRB protocols.

See also [notnews/extreme_recall](https://github.com/notnews/extreme_recall) for the standalone Study 1 (MTurk) R analysis and test suite.
