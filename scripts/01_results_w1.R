# Study 1 files 

# Libraries
library("tidyverse")
library("rio")
library("patchwork")
library("scales")
library("fixest")
library("lmerTest")
library("broom.mixed")

source(here::here("R", "dime.R"))
source(here::here("R", "answers.R"))
source(here::here("R", "tables.R"))
source(here::here("R", "figures.R"))

set.seed(20230101L)
dir.create(here::here("data", "build"), recursive = TRUE, showWarnings = FALSE)

# 1. Load the data ---

scores <- readRDS(here::here("data", "build", "politicians.rds")) |>
  filter(study == 1)
cfscores <- deframe(dplyr::select(scores, name, cfscore))
parties <- deframe(dplyr::select(scores, name, party))
by_name <- transmute(scores, politician = name, cfscore)

# One row per politician recalled
df_w1 <- import("data/turk/cleansurvey.dta") |>
  rename(ResponseId = uniqid)

ratings <- df_w1 |>
  distinct(ResponseId, recall_party, recall_order, recall_rating)

df_w1_survey <- df_w1 |>
  dplyr::select(-c(dem_ex_1:rep_ex_3, recall_party, recall_order, recall_rating, name, exec:legleader,
                   cfscore, dwnom1, dwnom2, cfscoresdyn)) |>
  distinct()

# 2. Code each answer ---

df_w1_complete <- df_w1 |>
  distinct(ResponseId, pick(dem_ex_1:rep_ex_3)) |>
  pivot_longer(cols = -ResponseId, names_to = c("recall_party", "recall_order"), names_pattern = "(dem|rep)_ex_(\\d)",
               values_to = "politician_as_entered") |>
  mutate(
    recall_order = as.numeric(recall_order),
    politician_as_entered = na_if(str_squish(politician_as_entered), ""),
    party_name = if_else(recall_party == "dem", "Democrat", "Republican")
  ) |>
  left_join(read_answers(1), by = c(politician_as_entered = "answer", party_name = "party_asked"),
            relationship = "many-to-one") |>
  rename(name_any_party = name) |>
  left_join(ratings, by = c("ResponseId", "recall_party", "recall_order"), relationship = "one-to-one") |>
  left_join(df_w1_survey, by = "ResponseId", relationship = "many-to-one") |>
  mutate(
    politician_party = case_match(
      name_any_party,
      "clinton, ambiguous" ~ "Democrat",
      "bush, ambiguous" ~ "Republican",
      .default = parties[name_any_party]
    ),
    # Politicians named under the other party do not count
    name = if_else(politician_party == party_name, name_any_party, NA),
    # First named = 1, third = 0
    number_inverse = (3 - recall_order) / 2
  ) |>
  mutate(allocate_ambiguous(name, list(
    "clinton, ambiguous" = by_extremity(by_name, c("bill clinton", "hillary clinton")),
    "bush, ambiguous" = by_extremity(by_name, c("george w bush", "george h. w. bush"))
  ))) |>
  rename(name_prop = prop, name_moderate = moderate, name_extreme = extreme) |>
  mutate(politicians_open_count = sum(!is.na(name)), .by = c(ResponseId, recall_party)) |>
  mutate(
    cfscore = cfscores[name_prop],
    extremity = scale_extremity(cfscore, party_name),
    extremity_moderate = scale_extremity(cfscores[name_moderate], party_name),
    extremity_extreme = scale_extremity(cfscores[name_extreme], party_name)
  )
stopifnot(!anyNA(df_w1_complete$politician_party[!is.na(df_w1_complete$name_any_party)]))
stopifnot(all(na.omit(df_w1_complete$name_prop) %in% scores$name))
saveRDS(df_w1_complete, here::here("data", "build", "study1_clean.rds"), compress = FALSE)

## Number of politicians that came to mind
df_w1_complete |> 
  ungroup() |> 
  dplyr::select(name_prop, recall_party) |> 
  group_by(recall_party) |>
  add_count() |> 
  group_by(name_prop,recall_party) |> 
  add_count(name = "recalled_frequency") |> 
  mutate(proportion = recalled_frequency/n) |> 
  arrange(-recalled_frequency) |> 
  distinct() |> 
  add_tally(recalled_frequency) 

# top 10 democrats
df_w1_complete |> 
  ungroup() |> 
  filter(recall_party == "dem") |> 
  dplyr::select(name_prop, recall_party) |> 
  group_by(recall_party) |>
  add_count() |> 
  group_by(name_prop,recall_party) |> 
  add_count(name = "recalled_frequency") |> 
  mutate(proportion = recalled_frequency/n) |> 
  arrange(-recalled_frequency) |> 
  distinct() |> 
  add_tally(recalled_frequency) 

# top 10 republicans
df_w1_complete |> 
  ungroup() |> 
  filter(recall_party == "rep") |>
  dplyr::select(name_prop, recall_party) |> 
  group_by(recall_party) |>
  add_count() |> 
  group_by(name_prop,recall_party) |> 
  add_count(name = "recalled_frequency") |> 
  mutate(proportion = recalled_frequency/n) |> 
  arrange(-recalled_frequency) |> 
  distinct() |> 
  add_tally(recalled_frequency) 


df_w1_complete |> 
  dplyr::select(ResponseId, recall_party, recall_order, name) |> 
  group_by(ResponseId, recall_party) |> 
  add_count(name = "recalled_number") |> 
  dplyr::select(ResponseId, recall_party,recalled_number) |> 
  distinct() |> 
  arrange(ResponseId) |> 
  ungroup() |> 
  add_tally(recalled_number, name = "recalled_total") |> 
  group_by(recalled_number) |> 
  add_count(name = "recalled_categories") |> 
  dplyr::select(recalled_categories, recalled_total) |> 
  distinct() |> 
  ungroup() |> 
  mutate(recalled_proportion = recalled_categories/sum(recalled_categories)) 

df_w1_complete |> 
  ungroup() |> 
  dplyr::select(ResponseId, party_name, politicians_open_count) |> 
  distinct() |> 
  dplyr::select(party_name, politicians_open_count) |> 
  group_by(party_name, politicians_open_count) |> 
  add_count() |> 
  distinct()





## Who is recalled
mention_shares <- df_w1_complete |>
  filter(!is.na(name_prop)) |>
  transmute(
    party = party_name,
    # Title case, except for "McCain" and other names already capitalized
    politician = if_else(str_detect(name_prop, "[A-Z]"), name_prop, str_to_title(name_prop)) |>
      str_replace("Mc(\\w)", \(x) paste0("Mc", str_to_upper(str_sub(x, 3)))) |>
      str_replace("Delano", "D.")
  ) |>
  count(party, politician, sort = TRUE) |>
  mutate(share = n / sum(n), .by = party)
print(mention_shares, n = 20)
mention_shares |>
  slice_max(n, n = 3, by = party) |>
  summarize(top_three = sum(share), .by = party) |>
  print()

# State and local politicians
mentions <- df_w1_complete |>
  filter(!is.na(name_prop)) |>
  left_join(scores, by = c(name_prop = "name"), relationship = "many-to-one")
mentions |>
  count(politician, state_or_local, sort = TRUE) |>
  mutate(share = n / sum(n)) |>
  filter(state_or_local) |>
  mutate(politicians = n(), total = sum(n), total_share = sum(share)) |>
  print(n = 25)
ggsave(here::here("figs", "recalled_office_w1.pdf"), plot_offices(mentions), width = 7.5, height = 4)

# Figure 1 and the full version in the SI
top_mentions <- slice_max(mention_shares, n, n = 20, by = party, with_ties = FALSE)
ggsave(here::here("figs", "recalled_politicians_w1.pdf"), plot_mentions(top_mentions), width = 9, height = 4.5)
ggsave(here::here("figs", "recalled_politicians_all_w1.pdf"), plot_mentions(mention_shares), width = 9, height = 11)

## Table 1
lm_1_1 <- feols(extremity ~ number_inverse, data = df_w1_complete, se = "cluster", cluster = "ResponseId")
lm_1_2 <- feols(extremity ~ number_inverse + party_name*number_inverse, data = df_w1_complete, se = "cluster", cluster = "ResponseId")


dir.create(here::here("tabs"), recursive = TRUE, showWarnings = FALSE)
etable(
  lm_1_1,
  lm_1_2,
  tex = TRUE,
  replace = TRUE,
  dict = c(
    extremity = "Ideological extremity",
    number_inverse = "Recall order (first = 1, third = 0)",
    party_nameRepublican = "Republican"
  ),
  digits = 3,
  file = here::here("tabs", "table_1.tex")
)
print(etable(lm_1_1, lm_1_2))

## Perceived extremity (appendix)
# Respondents rated each politician they named from 1 (very liberal) to 7 (very conservative)
df_perceived <- df_w1_complete |>
  filter(!is.na(name_prop)) |>
  mutate(perceived_extremity = (if_else(party_name == "Democrat", 8 - recall_rating, recall_rating) - 1) / 6)
lm_perceived <- list(
  feols(perceived_extremity ~ number_inverse, data = df_perceived, cluster = ~ResponseId),
  feols(perceived_extremity ~ number_inverse * party_name, data = df_perceived, cluster = ~ResponseId)
)
etable(
  lm_perceived,
  tex = TRUE,
  replace = TRUE,
  dict = c(
    perceived_extremity = "Perceived extremity",
    number_inverse = "Recall order (first = 1, third = 0)",
    party_nameRepublican = "Republican"
  ),
  digits = 3,
  file = here::here("tabs", "table_si_perceived_extremity.tex")
)
print(etable(lm_perceived))

# The gap with uncertainty over politicians too, and without the most-named one
print(etable(
  lm_1_1,
  feols(extremity ~ number_inverse, data = filter(df_w1_complete, name_prop != "barack obama")),
  cluster = ~ ResponseId + name_prop
))


# Politicians named under the wrong party, leaving aside George Washington, who had none
df_w1_complete |>
  filter(politician_party != party_name, politician_party != "Independent") |>
  count(party_name, name_any_party, sort = TRUE) |>
  mutate(total = sum(n)) |>
  print()

## Closed ended analysis

# dem_ex_mc files everyone who picked Al Gore under Harry Reid. demlead4 is the
# answer Qualtrics recorded.
picked_gore <- import("data/turk/cleansurvey.dta") |>
  filter(demlead4 == "Al Gore") |>
  distinct(uniqid)

df_closed_w1  <- import("data/turk/clean_names.dta") |> 
  dplyr::select(uniqid, dem_ex_mc, rep_ex_mc) |> 
  mutate(dem_ex_mc = ifelse(uniqid %in% picked_gore$uniqid, "Al Gore", dem_ex_mc)) |>
  mutate(dem_ex_mc = ifelse(dem_ex_mc == "", NA, dem_ex_mc), 
         rep_ex_mc = ifelse(rep_ex_mc == "", NA, rep_ex_mc)) |> 
  filter(!is.na(dem_ex_mc) & !is.na(rep_ex_mc)) |> 
  rename(ResponseId = uniqid) |> 
  pivot_longer(cols= -ResponseId,
               names_to = "party",
               values_to = "politician") |> 
  mutate(selected = 1)


df_w1_ids <- 
  df_closed_w1 |> 
  dplyr::select(ResponseId) |> 
  distinct()

df_closed_w1_pols <-
  enframe(c("John F. Kennedy", "George W. Bush", "Barack Obama", 
            "John McCain", "Harry Reid", "Ronald Reagan", 
            "Bill Clinton", "Sarah Palin", "Hillary Clinton", 
            "Nancy Pelosi", "Mitt Romney", "Ted Kennedy", 
            "Ted Cruz", "Rand Paul", "Chris Christie", 
            "Franklin D. Roosevelt", "Jeb Bush", "John Kerry", 
            "Mitch McConnell", "Paul Ryan", "Joe Biden", 
            "Michele Bachmann", "Marco Rubio", "Eric Cantor", 
            "John Boehner", "Barney Frank", "Al Gore")) |> 
  dplyr::select(-name) |> 
  rename(politician = value)


df_closed_longformat_w1 <- 
  crossing(df_w1_ids, df_closed_w1_pols) |> 
  left_join(df_closed_w1) |> 
  group_by(politician) |> 
  fill(party, .direction = "updown") |> 
  mutate(party = ifelse(is.na(party), "dem_ex_mc", party),
         party = str_remove_all(party, "_ex_mc"),
         selected = ifelse(is.na(selected), 0, selected)) |> 
  ungroup() |>
  left_join(dplyr::select(scores, politician = name, politician_gender, politician_race, office, recent),
            by = "politician", relationship = "many-to-one") |>
  # On the scale of the open-ended question
  mutate(extremity = scales::rescale(
    extremity(cfscores[politician], if_else(party == "dem", "Democrat", "Republican")),
    from = range(extremity(df_w1_complete$cfscore, df_w1_complete$party_name), na.rm = TRUE)
  )) |>
  mutate(office = fct_relevel(office, "president"),
         politician_gender = fct_relevel(politician_gender, "female"),
         politician_race = fct_relevel(politician_race, "non-white"))
stopifnot(!anyNA(df_closed_longformat_w1$office))


saveRDS(df_closed_longformat_w1, here::here("data", "build", "study1_closed.rds"), compress = FALSE)

## Longform analysis
lm_1_null <- lm(selected ~ 1, data = df_closed_longformat_w1)
print(summary(lm_1_null))

lm_1 <- lmer(selected ~ extremity + (1 | ResponseId) + (1 | politician), data = df_closed_longformat_w1)
lm_2 <- lmer(selected ~ extremity + recent + politician_race + politician_gender + office + (1 | ResponseId) + (1 | politician), data = df_closed_longformat_w1)
# Kennedy and Roosevelt have no extremity score, so estimate recency without it too
lm_3 <- lmer(selected ~ recent + politician_race + politician_gender + office + (1 | ResponseId) + (1 | politician), data = df_closed_longformat_w1)

save_closed_ended_table(
  list(lm_1, lm_2, lm_3),
  c(
    "(Intercept)" = "Intercept",
    "extremity" = "Extremity",
    "recentyes" = "Contemporaneous",
    "officevice president" = "Vice president",
    "officesecretary of state" = "Secretary of state",
    "officerepresentative" = "House",
    "officesenator" = "Senate",
    "officegovernor" = "Governor",
    "politician_racewhite" = "Race: White",
    "politician_gendermale" = "Gender: Male"
  ),
  title = "Predicting what kinds of politicians are selected in closed-ended questions (Study 1)",
  label = "table:closed_biases_w1",
  file = here::here("tabs", "table_2.tex")
)
print(bind_rows(
  mutate(tidy(lm_1, effects = "fixed"), model = "Model 1"),
  mutate(tidy(lm_2, effects = "fixed"), model = "Model 2"),
  mutate(tidy(lm_3, effects = "fixed"), model = "Model 3")
))


## Figure 3
fig_3 <- df_w1_complete |>
  transmute(
    ResponseId,
    extremity,
    party = party_name,
    partisan = if_else(pship %in% c("Democrat", "Republican"), pship, NA)
  ) |>
  plot_partisanship()
ggsave(here::here("figs", "partisanship_w1.pdf"), fig_3, width = 6, height = 5)

## Inline numbers
df_w1_complete |> 
  ungroup() |> 
  dplyr::select(ResponseId, party_name, politicians_open_count) |> 
  distinct() |> 
  dplyr::select(politicians_open_count) |> 
  group_by(politicians_open_count) |> 
  add_count() |> 
  distinct() |> 
  ungroup() |> 
  mutate(poportion = n/sum(n))

df_w1_complete |> 
  ungroup() |> 
  filter(recall_party == "dem") |> 
  dplyr::select(name) |> 
  add_count() |> 
  group_by(name) |> 
  add_count(name = "recalled_frequency") |> 
  mutate(proportion = recalled_frequency/n) |> 
  arrange(-recalled_frequency) |> 
  distinct() |> 
  add_tally(recalled_frequency) |> 
  ungroup() |> 
  add_tally(recalled_frequency) |> 
  print(n = 15)



# Number of three politicians
df_w1_complete |> 
  dplyr::select(ResponseId, politicians_open_count) |> 
  distinct() |> 
  add_count(politicians_open_count) |> 
  dplyr::select(politicians_open_count, n) |> 
  distinct()
