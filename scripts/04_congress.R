# 04_congress.R
# Compare the extremity of recalled politicians with their party in Congress.
# Writes figs/extremity_w1.pdf (Figure 2), figs/extremity_w2.pdf (Figure 5) and
# tabs/table_si_congress.tex. Also writes tabs/table_si_score_choice.tex, which
# repeats column 1 of Table 1 with the scores collected in 2013, and
# tabs/table_si_filled_scores.tex, which adds politicians without a CFscore, and
# tabs/table_si_dw_nominate.tex, which uses DW-NOMINATE instead of the CFscore.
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

politician_scores <- read_build("politicians.rds") |>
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

# 5. Recall order with DW-NOMINATE filling in the missing CFscores ---

# DIME starts in 1979, so earlier presidents such as Kennedy have no CFscore. Where
# they have a DW-NOMINATE score, predict their CFscore from it, using the recalled
# politicians of the same party and study who have both.
all_mentions <- list(
  read_build("study1_clean.rds") |>
    transmute(study = 1, ResponseId, party = party_name, name = name_prop, number_inverse),
  read_build("study2_analysis.rds")$df_er_open_w2 |>
    transmute(study = 2, ResponseId, party = party_open_q, name = politican_clean_prop, number_inverse)
) |>
  map(\(data) {
    data <- data |>
      drop_na(name) |>
      left_join(
        select(read_build("politicians.rds"), study, name, politician, office, cfscore, dwnom1),
        by = c("study", "name"),
        relationship = "many-to-one"
      )
    prediction <- lm(cfscore ~ dwnom1 * party, distinct(data, politician, .keep_all = TRUE))
    mutate(data, filled = coalesce(cfscore, predict(prediction, data)))
  })

all_mentions |>
  list_rbind() |>
  filter(is.na(cfscore), !is.na(filled)) |>
  count(study, politician, filled, sort = TRUE) |>
  mutate(total = sum(n), .by = study) |>
  print(n = Inf)

fill_models <- map(all_mentions, \(data) {
  map(c("cfscore", "filled"), \(score) {
    fixest::feols(
      extremity ~ number_inverse,
      data = mutate(data, extremity = scale_extremity(.data[[score]], party)),
      cluster = ~ResponseId
    )
  })
}) |>
  list_flatten()

fixest::etable(
  fill_models,
  tex = TRUE,
  replace = TRUE,
  headers = c("Study 1", "Study 1, filled in", "Study 2", "Study 2, filled in"),
  dict = c(extremity = "Ideological extremity", number_inverse = "Recall order (first = 1, third = 0)"),
  digits = 3,
  file = here::here("tabs", "table_si_filled_scores.tex")
)
print(fixest::etable(fill_models))

# 6. Recall order with DW-NOMINATE instead of the CFscore ---

estimate_gap <- function(data, score, keep) {
  model <- data |>
    mutate(extremity = scale_extremity(.data[[score]], party)) |>
    filter({{ keep }}) |>
    fixest::feols(extremity ~ number_inverse, data = _, cluster = ~ ResponseId + politician)
  tibble(
    gap = coef(model)[["number_inverse"]],
    se = fixest::se(model)[["number_inverse"]],
    n = nobs(model)
  )
}

compare_measures <- function(data) {
  map(c(cf = "cfscore", dw = "dwnom1"), \(score) {
    list(
      "Everyone" = estimate_gap(data, score, TRUE),
      "No presidents or vice presidents" = estimate_gap(data, score, !office %in% c("president", "vice president")),
      "Members of Congress only" = estimate_gap(data, score, office %in% c("senator", "representative")),
      "No Obama, Biden, or Trump" = estimate_gap(
        data, score, !politician %in% c("Barack Obama", "Joe Biden", "Donald Trump")
      )
    ) |>
      list_rbind(names_to = "politicians")
  }) |>
    list_rbind(names_to = "measure") |>
    pivot_wider(names_from = measure, values_from = c(gap, se, n), names_vary = "slowest")
}

measures <- map(all_mentions, compare_measures) |>
  set_names("Study 1", "Study 2") |>
  list_rbind(names_to = "study")
print(measures, width = Inf)

measures |>
  select(-study) |>
  knitr::kable(
    format = "latex",
    booktabs = TRUE,
    linesep = "",
    digits = c(0, 3, 3, 0, 3, 3, 0),
    format.args = list(big.mark = ","),
    col.names = c("Politicians", rep(c("Difference", "SE", "N"), 2))
  ) |>
  kableExtra::add_header_above(c(" " = 1, "CF-Score" = 3, "DW-NOMINATE" = 3)) |>
  kableExtra::pack_rows(index = table(measures$study)) |>
  writeLines(here::here("tabs", "table_si_dw_nominate.tex"))
