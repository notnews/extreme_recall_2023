# Extreme Recall (2023)

Replication materials for [Extreme Recall: Which Politicians Come to Mind?](https://doi.org/10.1080/17457289.2025.2474411).

[Author manuscript](ms/recall.pdf) · [March 13, 2025 manuscript](ms/archive/2025-03-13.pdf)

The December 28 author manuscript updates the recall counts, Table SI 1.1 and Figures SI 1.2–1.4. The journal article and model tables are unchanged.

## State and local politicians

In Study 2, 362 respondents were asked which state or local politicians came to mind for each party. The other 371 answered questions about issues. Of the 362 asked, 14 left both prompts blank. After excluding entries marked `drop` in the [coding file](data/politicians/state_politicians.csv), **50 of 362 (13.8%)** had no entry for either party. Excluding entries marked `federal` as well gives **68 of 362 (18.8%)**.

These counts describe what people entered. Establishing who named a state or local official in their own state would require checking identities, offices, jurisdictions and party affiliations. The data processing alone cannot substantiate the claim in the [March manuscript](ms/archive/2025-03-13.pdf) that over 40% could not name one.

The survey export contains 904 records. The two attention checks retain 733 distinct responses, as in Table 4. The March manuscript reports 730. The archived materials do not explain that difference.

## Number of entries per party prompt

Each respondent contributes one count for each party, including when the counts are equal. For example, someone who lists two Republicans and two Democrats contributes two observations of two. The state and local questions contribute 724 observations. Of these, 186 (25.7%) have no retained entry. A respondent can leave one prompt blank and still answer the other.

| Study 2, Table SI 1.1 | Mean | Median | Std. dev. | Prompts | Respondents |
|---|---:|---:|---:|---:|---:|
| [Open, all](figures/recalled_open_proportion.png) | 2.18 | 3 | 1.02 | 1,466 | 733 |
| [Closed, all](figures/number_politicians_closed_proportion.png) | 7.30 | 7 | 3.83 | 1,466 | 733 |
| [Open, state and local](figures/number_recalled_state_proportion.png) | 1.46 | 1 | 1.15 | 724 | 362 |

For the general open-ended questions, 79 of 688 party prompts (11.5%) in Study 1 and 684 of 1,466 (46.7%) in Study 2 had fewer than three retained mentions. In Study 2, Joseph Biden, Barack Obama and Donald Trump account for 1,431 of 3,195 mentions (44.8%) after excluding mentions that do not match the party in the question.

## Reproducing the counts

From the repository root with R, tidyverse and readxl installed, run

```sh
Rscript --vanilla scripts/recall_counts.R
Rscript --vanilla tests/recall_counts.R
```

The first command prints the Study 2 counts and generates Figures SI 1.2–1.4. The second checks the routing, party labels, exclusions and plotted distributions. Matching uses lowercase text with spaces collapsed, as in the [dictionary preparation](scripts/keep_old/state_reduced.R). Each retained slot counts once, including repeated entries.

[Study 1](scripts/01_results_w1.R) computes the general prompt counts in `study1_counts`. Its separate Table 2 analysis requires a score missing from the archived choice file. The available `extremity` column covers only 22 of 27 choices and omits all those coded as noncontemporary.

## Author manuscript

The archive contains the PDF without its original LaTeX source. The
[affected passages](ms/counts.tex) use the same type and pagination.
After generating the figures, run `uv run ms/build.py` from the repository
root with pdfLaTeX, CM-Super and booktabs installed. The script checks
the original PDF against its recorded checksum, replaces the passages and
figures, and verifies the page changes, outline and link destinations.
