# 04_congress.R
# Compare the extremity of recalled politicians with their party in Congress.
# Writes figs/extremity_w1.pdf (Figure 2), figs/extremity_w2.pdf (Figure 5) and
# tabs/table_si_congress.tex. Also writes tabs/table_si_score_choice.tex, which
# repeats column 1 of Tables 1 and 3 with other DIME scores. Reads data/build/ files from scripts 01 and 02.
#
# Both groups are scored from the same DIME release with the same rule
# (R/dime.R), using cycles up to the last election before the survey. Study 1's
# other results use the scores collected in 2013, which are on a different scale.

library(tidyverse)

source(here::here("R", "dime.R"))

dime <- read_dime()

# Higher = further from the other party
extremity <- function(cfscore, party) if_else(party == "Democrat", -cfscore, cfscore)

score <- function(ids, through) {
  latest_dime_scores(dime, ids, through) |>
    select(bonica.rid, recipient.cfscore.dyn)
}

# 1. Score recalled politicians and Congress ---

w1_ids <- read_csv(here::here("data", "politicians", "w1_dime_ids.csv"), show_col_types = FALSE)

recalled_w1 <- readRDS(here::here("data", "build", "study1_clean.rds")) |>
  ungroup() |>
  transmute(ResponseId, number_inverse, name = str_squish(name_prop), party = party_name) |>
  inner_join(w1_ids, by = "name", relationship = "many-to-one") |>
  left_join(score(w1_ids$bonica.rid, through = 2012), by = "bonica.rid") |>
  transmute(ResponseId, number_inverse, party, extremity = extremity(recipient.cfscore.dyn, party))

recalled_w2 <- readRDS(here::here("data", "build", "study2_analysis.rds"))$df_er_open_w2 |>
  transmute(party = party_open_q, extremity = extremity(recipient.cfscore.dyn_prop, party))

# DIME marks these people as winning a seat they did not win that year. 2012: Donald
# Payne Sr. (died in office), Robert Turner, Michael Williams. 2020: Sander Levin
# (retired in 2018), Sarah Smith, Kiran Sreepada, Mark Pickrell, David Young.
not_winners <- list(
  "2012" = c("cand791", "cand1185", "cand45173"),
  "2020" = c("cand619", "cand140786", "cand153663", "cand154606", "cand186559")
)

# Everyone who won the latest House race or one of the last three Senate races
score_congress <- function(last_cycle) {
  winners <- dime |>
    filter(
      gwinner == "W",
      !is.na(party_name),
      !bonica.rid %in% not_winners[[as.character(last_cycle)]],
      (seat == "federal:house" & cycle == last_cycle) |
        (seat == "federal:senate" & cycle %in% (last_cycle - c(0, 2, 4)))
    ) |>
    distinct(bonica.rid, party = party_name)

  winners |>
    left_join(score(winners$bonica.rid, through = last_cycle), by = "bonica.rid") |>
    transmute(party, extremity = extremity(recipient.cfscore.dyn, party))
}

scores <- list(
  "Study 1" = list(Recalled = recalled_w1, Congress = score_congress(2012)),
  "Study 2" = list(Recalled = recalled_w2, Congress = score_congress(2020))
) |>
  map(\(study) list_rbind(study, names_to = "group")) |>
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

# 4. Column 1 of Tables 1 and 3 with other scores ---

mentions_w1 <- readRDS(here::here("data", "build", "study1_clean.rds")) |>
  ungroup() |>
  mutate(name = str_squish(name_prop)) |>
  left_join(w1_ids, by = "name", relationship = "many-to-one") |>
  transmute(ResponseId, number_inverse, party = party_name, bonica.rid,
            extremity = recipient.cfscore.dyn_scaled_prop_comb)

# `bonica.rid` is who the answer was first coded as. An ambiguous "Bush" or
# "Clinton" may have been allocated to the other one.
mentions_w2 <- readRDS(here::here("data", "build", "study2_analysis.rds"))$df_er_open_w2 |>
  filter(!is.na(politican_clean_count)) |>
  transmute(
    ResponseId, number_inverse, party = party_open_q,
    bonica.rid = case_when(
      str_starts(politican_clean_prop, "Bill Clinton") ~ "cand3333nominee",
      str_starts(politican_clean_prop, "Hillary Clinton") ~ "cand1572nominee",
      str_starts(politican_clean_prop, "George W Bush") ~ "cand3334nominee",
      str_starts(politican_clean_prop, "George HW Bush") ~ "cand3332nominee",
      .default = bonica.rid
    )
  )

rescore <- function(mentions, through, min_donors) {
  scores <- latest_dime_scores(dime, unique(mentions$bonica.rid), through, min_donors) |>
    select(bonica.rid, recipient.cfscore.dyn)
  mentions |>
    left_join(scores, by = "bonica.rid") |>
    mutate(extremity = scales::rescale(extremity(recipient.cfscore.dyn, party)))
}

score_choices <- list(
  mentions_w1,
  rescore(mentions_w1, through = 2012, min_donors = MIN_DONORS),
  rescore(mentions_w1, through = 2012, min_donors = 0),
  rescore(mentions_w2, through = 2020, min_donors = MIN_DONORS),
  rescore(mentions_w2, through = 2020, min_donors = 0)
) |>
  map(\(data) fixest::feols(extremity ~ number_inverse, data = data, cluster = ~ResponseId))

fixest::etable(
  score_choices,
  tex = TRUE,
  replace = TRUE,
  headers = list(
    "Study" = c("Study 1", "Study 1", "Study 1", "Study 2", "Study 2"),
    "Scores" = c("2013 file", "Current DIME", "Current DIME", "Current DIME", "Current DIME"),
    "Minimum donors" = c("None", "25", "None", "25", "None")
  ),
  dict = c(extremity = "Ideological extremity", number_inverse = "Recall order (first = 1, third = 0)"),
  digits = 3,
  file = here::here("tabs", "table_si_score_choice.tex")
)
print(fixest::etable(score_choices))
