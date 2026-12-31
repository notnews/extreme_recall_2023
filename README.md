# Extreme Recall: Which Politicians Come to Mind?

Replication materials for Gaurav Sood and Daniel Weitzel, *Extreme Recall: Which Politicians Come to Mind?* (*Journal of Elections, Public Opinion and Parties*, 2025).

## Main findings

When Americans think of the Democratic or Republican Party, a small set of national leaders dominates recall, and the politicians named first are more ideologically extreme than those named later: by 0.16 in Study 1 and 0.12 in Study 2, first to third, on a 0-to-1 scale. Much of the Study 2 gap is Donald Trump; without him it is 0.03. In both studies and both parties, recalled politicians are more extreme on average than the party's members of Congress ([tabs/table_si_congress.tex](tabs/table_si_congress.tex)).

In Study 1 (MTurk; 997 Democratic and 974 Republican open-ended mentions, 961 and 931 of them with dynamic DIME CFscores), Barack Obama accounts for 32.0% of Democratic mentions, while John Boehner (15.4%) and George W. Bush (14.1%) lead Republican mentions. On the 0-to-1 rescaled dynamic CFscore scale, mean extremity is 0.613 for Democratic mentions and 0.672 for Republican mentions (proportional coding for ambiguous Bush and Clinton mentions; see [tabs/table_si_2_2.tex](tabs/table_si_2_2.tex) for moderate and extreme bounds).

In Study 2 (Lucid, January 2024; 1,634 Democratic and 1,599 Republican mentions, 1,571 and 1,516 of them with CFscores), three leaders account for most open-ended recall in each party. Joe Biden (35.1%), Barack Obama (15.7%), and Kamala Harris (13.8%) make up 64.6% of Democratic mentions. Donald Trump (37.3%), Ron DeSantis (12.3%), and Nikki Haley (6.4%) make up 56.0% of Republican mentions. Mean scaled extremity is 0.757 for Democratic mentions and 0.843 for Republican mentions. Respondents name 2.21 leaders on average per party ([tabs/table_si_1_1.tex](tabs/table_si_1_1.tex)).

Half of Study 2 (362 people) was also asked which state or local leaders come to mind for each party in their state. Of these, 108 (30%) named no state or local politician from their state. Counting members of, and candidates for, Congress from their state as well, 88 (24%) named no one. Each answer is hand-coded against the respondent's state in [state_politicians_coded.csv](data/politicians/state_politicians_coded.csv); the categories are defined in `scripts/00_survey_df_clean.R`. The original coding, by name only, is in [state_politicians.csv](data/politicians/state_politicians.csv).

## Repository layout

| Path | Contents |
|---|---|
| `data/turk/` | Study 1 (MTurk) survey data |
| `data/lucid/` | Study 2 (Lucid, January 2024) survey data, codebook, and questionnaire |
| `data/politicians/` | `answers.csv` (the politician each distinct answer refers to), `politician_names.csv` (how each study writes a name), `politician_dime_ids.csv` and `politician_icpsr_ids.csv` (every DIME and Voteview record of each politician), `politician_facts.csv` (party, gender and race), `politician_offices.csv` (office and recency as of each survey) |
| `data/cf_scores/` | DIME recipient CFscores (1979–2020) |
| `data/voteview/` | DW-NOMINATE scores of members of Congress and presidents, downloaded from [Voteview](https://voteview.com/data) on December 31, 2026 |
| `data/kim_et_al/` | Media coverage replication files from Kim et al. |
| `R/answers.R` | Match answers to politicians, and allocate ambiguous names such as "Bush" |
| `R/dime.R` | The rule for each politician's DIME score: the last real campaign before the survey |
| `R/figures.R` | Shared layouts for Figures 1 and 4, for Figures 3 and 6, and for the office figures |
| `R/tables.R` | Shared layout for Tables 2 and 4 |
| `scripts/00_politicians.R` | Gather each politician's party, gender, race, office, DIME score and DW-NOMINATE score once, for all the analyses |
| `scripts/00_survey_df_clean.R` | Clean and code Study 2 open-ended, closed-ended, issue, and state responses |
| `scripts/01_results_w1.R` | Study 1 main-text estimates and figures |
| `scripts/02_results_w2.R` | Study 2 main-text estimates and figures |
| `scripts/03_si.R` | Supporting Information figures and tables |
| `scripts/04_congress.R` | Compare recalled politicians with their party in Congress, and repeat Table 1 with the scores collected in 2013 |
| `scripts/05_media.R` | Relate recall in Study 1 to screen time on cable news |
| `figs/` | Rendered figures |
| `tabs/` | Generated LaTeX table fragments (`table_1.tex` to `table_5.tex`, `table_si_1_1.tex`, `table_si_2_2.tex`, `table_si_congress.tex`, `table_si_gender.tex`, `table_si_ideology.tex`, `table_si_media_no_obama.tex`, `table_si_media_observed.tex`, `table_si_score_choice.tex`) |
| `tests/testthat/` | Regression tests for coding and scaling invariants |
| `ms/` | Manuscript (`ms/recall.pdf`) |
| `admin/` | IRB protocols |

## Reproduce the analysis

From the repository root with R (>= 4.3) and the packages in [DESCRIPTION](DESCRIPTION):

```sh
make analysis   # run Study 1, Study 2, SI, and Congress scripts
make test       # run analysis and testthat regression suite
```

For the standalone Study 1 R analysis and full test suite, see [notnews/extreme_recall](https://github.com/notnews/extreme_recall).
