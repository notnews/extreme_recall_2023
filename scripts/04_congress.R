# 04_congress.R
# Compare the extremity of recalled politicians with their party in Congress.
# Writes figs/extremity_w1.pdf (Figure 2), figs/extremity_w2.pdf (Figure 5) and
# tabs/table_si_congress.tex. Also writes tabs/table_si_score_choice.tex, which
# repeats column 1 of Table 1 with the scores collected in 2013.
# Reads data/build/ files from scripts 00, 01 and 02.

library(tidyverse)

source(here::here("R", "dime.R"))

read_build <- \(file) readRDS(here::here("data", "build", file))

# 1. Recalled politicians and Congress ---

recalled_w1 <- read_build("study1_clean.rds") |>
  transmute(party = party_name, extremity = extremity(cfscore, party))
recalled_w2 <- read_build("study2_analysis.rds")$df_er_open_w2 |>
  transmute(party = party_open_q, extremity = extremity(cfscore, party))
congress <- read_build("congress_scores.rds") |>
  transmute(study, party, extremity = extremity(cfscore, party))

scores <- list(
  "Study 1" = list(Recalled = recalled_w1, Congress = filter(congress, study == 1)),
  "Study 2" = list(Recalled = recalled_w2, Congress = filter(congress, study == 2))
) |>
  map(\(study) list_rbind(map(study, \(data) select(data, party, extremity)), names_to = "group")) |>
  list_rbind(names_to = "study") |>
  drop_na(extremity) |>
  mutate(group = fct_relevel(group, "Recalled"))

# 2. Table ---

summary_scores <- scores |>
  summarize(
    n = n(),
    mean = mean(extremity),
    median = median(extremity),
    sd = sd(extremity),
    .by = c(study, party, group)
  ) |>
  arrange(study, party, group)
print(summary_scores)

summary_scores |>
  mutate(group = if_else(group == "Recalled", "Recalled politicians (mentions)", "Members of Congress")) |>
  knitr::kable(
    format = "latex",
    booktabs = TRUE,
    linesep = "",
    digits = 2,
    format.args = list(big.mark = ","),
    col.names = c("Study", "Party", "Group", "N", "Mean", "Median", "SD")
  ) |>
  writeLines(here::here("tabs", "table_si_congress.tex"))

# 3. Figures ---

plot_extremity <- function(data) {
  means <- summarize(data, extremity = mean(extremity), .by = c(party, group))

  ggplot(data, aes(extremity, fill = party)) +
    geom_histogram(aes(y = after_stat(width * density)), binwidth = 0.1, boundary = 0) +
    geom_vline(aes(xintercept = extremity), means, linetype = "dashed") +
    facet_grid(group ~ party) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_manual(values = c(Democrat = "blue", Republican = "#f8766d")) +
    labs(x = "Extremity (dynamic CF-Score, higher = more extreme)", y = "Share") +
    theme_bw() +
    theme(legend.position = "none")
}

c("Study 1" = "extremity_w1.pdf", "Study 2" = "extremity_w2.pdf") |>
  iwalk(\(file, name) {
    ggsave(here::here("figs", file), plot_extremity(filter(scores, study == name)), width = 7.5, height = 5)
  })

# 4. Table 1, column 1, with the scores collected in 2013 ---

politician_scores <- read_build("politician_scores.rds") |>
  filter(study == 1) |>
  select(name_prop = name, cfscore_2013)
mentions <- read_build("study1_clean.rds") |>
  left_join(politician_scores, by = "name_prop", relationship = "many-to-one")

score_choices <- list(mentions, mutate(mentions, extremity = scale_extremity(cfscore_2013, party_name))) |>
  map(\(data) fixest::feols(extremity ~ number_inverse, data = data, cluster = ~ResponseId))

fixest::etable(
  score_choices,
  tex = TRUE,
  replace = TRUE,
  headers = c("DIME 3.1", "2013 file"),
  dict = c(extremity = "Ideological extremity", number_inverse = "Recall order (first = 1, third = 0)"),
  digits = 3,
  file = here::here("tabs", "table_si_score_choice.tex")
)
print(fixest::etable(score_choices))
