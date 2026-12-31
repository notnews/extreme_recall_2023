# 00_politicians.R
# Gather what we know about every politician, once, for all the analyses: party,
# gender, race and office, which we coded, and a score from one DIME release.
# Writes to data/build/:
#   politicians.rds         one row per study and name, as that study writes it
#   congress_scores.rds     one row per study and member of Congress
# The scoring rule is in R/dime.R.

library(tidyverse)

source(here::here("R", "dime.R"))

dir.create(here::here("data", "build"), recursive = TRUE, showWarnings = FALSE)
read_politicians <- \(file) read_csv(here::here("data", "politicians", file), show_col_types = FALSE)

# The last election before each survey (November 2013 and January 2024). This
# DIME release (3.1) ends in 2020.
last_cycle <- c("1" = 2012, "2" = 2020)

dime <- read_dime()

# 1. Recalled and listed politicians ---

names <- read_politicians("politician_names.csv")
# Every DIME record of each politician, and of members of Congress with more than
# one. A politician with no DIME record has a row with an empty ID.
ids <- read_politicians("politician_dime_ids.csv")
stopifnot(
  all(names$politician %in% ids$politician),
  !anyDuplicated(names[c("study", "name")]),
  all(ids$bonica.rid %in% c(dime$bonica.rid, NA))
)
ids <- drop_na(ids, bonica.rid)

# The scores collected in 2013, on that release's scale, for a robustness check
names_2013 <- names |>
  filter(study == 1) |>
  pivot_longer(c(name, politician), values_to = "name", names_to = NULL, cols_vary = "slowest") |>
  mutate(politician = rep(names$politician[names$study == 1], 2), name = str_remove_all(str_to_lower(name), "[.']")) |>
  bind_rows(read_politicians("names_in_2013_scores.csv")) |>
  distinct(name, politician)
scores_2013 <- rio::import(here::here("data", "turk", "names_scores.dta")) |>
  summarize(cfscore_2013 = mean(cfscoresdyn), .by = name) |>
  inner_join(names_2013, by = "name", relationship = "one-to-one") |>
  transmute(study = 1, politician, cfscore_2013)

# `party` is the major party a politician last ran with. `office` is the last
# elected office they held or had just won, or cabinet department they led.
# `office` and `recent` are as of each survey. Race was coded for the politicians
# on the closed-ended lists, everyone named in Study 1 and those who are not white,
# so a blank in Study 2 counts as white.
state_offices <- c("governor", "other state office", "state legislator", "local office", "state party leader")
facts <- read_politicians("politician_offices.csv") |>
  left_join(read_politicians("politician_facts.csv"), by = "politician", relationship = "many-to-one", unmatched = "error") |>
  mutate(
    race = if_else(!is.na(gender), coalesce(race, "white"), NA),
    # Presidential nominees such as Mitt Romney are national politicians
    state_or_local = office %in% state_offices & presidential_nominee == "no"
  ) |>
  select(study, politician, party, politician_gender = gender, politician_race = race, office, recent, state_or_local)
stopifnot(
  setequal(paste(facts$study, facts$politician), paste(names$study, names$politician)),
  !anyNA(facts$recent[facts$study == 1])
)

politicians <- map(last_cycle, \(cycle) score_politicians(dime, ids, cycle)) |>
  list_rbind(names_to = "study") |>
  mutate(study = as.numeric(study)) |>
  right_join(names, by = c("study", "politician"), relationship = "one-to-many") |>
  left_join(facts, by = c("study", "politician"), relationship = "many-to-one") |>
  left_join(scores_2013, by = c("study", "politician"), relationship = "many-to-one") |>
  relocate(study, name)
saveRDS(politicians, here::here("data", "build", "politicians.rds"))

politicians |>
  distinct(study, politician, cfscore) |>
  summarize(politicians = n(), scored = sum(!is.na(cfscore)), .by = study) |>
  print()

# 2. Members of Congress ---

not_winners <- read_politicians("dime_not_winners.csv")

# Everyone who won the latest House race or one of the last three Senate races
score_congress <- function(last_cycle) {
  winners <- dime |>
    filter(
      gwinner == "W",
      !is.na(party_name),
      !bonica.rid %in% not_winners$bonica.rid[not_winners$cycle == last_cycle],
      (seat == "federal:house" & cycle == last_cycle) |
        (seat == "federal:senate" & cycle %in% (last_cycle - c(0, 2, 4)))
    ) |>
    left_join(ids, by = "bonica.rid") |>
    mutate(politician = coalesce(politician, bonica.rid)) |>
    distinct(politician, party = party_name)
  member_ids <- ids |>
    bind_rows(tibble(politician = winners$politician, bonica.rid = winners$politician)) |>
    filter(politician %in% winners$politician, bonica.rid %in% dime$bonica.rid)

  dime |>
    score_politicians(member_ids, last_cycle) |>
    select(politician, cfscore) |>
    inner_join(winners, by = "politician")
}

congress_scores <- map(last_cycle, score_congress) |>
  list_rbind(names_to = "study") |>
  mutate(study = as.numeric(study))
saveRDS(congress_scores, here::here("data", "build", "congress_scores.rds"))
