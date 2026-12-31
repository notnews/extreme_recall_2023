# Study 2

# Libraries
library("tidyverse")
library("fixest")
library("scales")
library("lmerTest")
library("broom.mixed")

source(here::here("R", "dime.R"))
source(here::here("R", "tables.R"))
source(here::here("R", "figures.R"))

# Source the data file
source("scripts/00_survey_df_clean.R")

## Data
df_er_open_w2 <-
  df_er_open_w2 |> 
  ungroup() |> 
  # politican_clean_count is missing when the politician belongs to the other
  # party, so none of the scores should count.
  mutate(across(c(politican_clean_prop, politican_clean_moderate, politican_clean_extreme),
                \(name) if_else(is.na(politican_clean_count), NA, name)),
         cfscore = cfscores[politican_clean_prop],
         extremity = scale_extremity(cfscore, party_open_q),
         extremity_moderate = scale_extremity(cfscores[politican_clean_moderate], party_open_q),
         extremity_extreme = scale_extremity(cfscores[politican_clean_extreme], party_open_q),
         # First named = 1, third = 0
         number_inverse = (3 - number) / 2) |>
  left_join(dplyr::select(scores, name, politician_gender), by = c(politican_clean_prop = "name"))


df_selected <- 
  df_er_closed |> 
  drop_na(politicians_closed) |> 
  transmute(politicians_closed, ResponseId, selected = 1)

# Listed politicians with a score, which leaves out Kennedy and Nixon
df_long <-
  df_er_closed |> 
  drop_na(cfscore) |> 
  mutate(party_name = if_else(party == "dem", "Democrat", "Republican")) |>
  distinct(politicians_closed, party_name, politician_gender, politician_race, office, recent, cfscore) |>
  mutate(extremity = scale_extremity(cfscore, party_name),
         office = fct_relevel(office, "president"),
         politician_gender = fct_relevel(politician_gender, "female"),
         politician_race = fct_relevel(politician_race, "non-white"))
stopifnot(!anyNA(df_long))

df_closed_long_w2 <- 
  crossing(df_long, distinct(df_er_closed, ResponseId)) |> 
  left_join(df_selected, by = c("politicians_closed", "ResponseId")) |> 
  mutate(selected = replace_na(selected, 0)) |> 
  left_join(df_er_participants)

rm(df_long, df_selected)

saveRDS(
  list(
    df_er_open_w2 = df_er_open_w2,
    df_er_closed = df_er_closed,
    df_closed_long_w2 = df_closed_long_w2,
    df_er_state_open = df_er_state_open,
    df_er_issues_open = df_er_issues_open
  ),
  here::here("data", "build", "study2_analysis.rds"),
  compress = FALSE
)


## Who is recalled
# politican_clean_count leaves out wrong-party answers, as the paper describes
mentions <- df_er_open_w2 |>
  filter(!is.na(politican_clean_count)) |>
  # Facts follow the person an ambiguous name was allocated to
  select(ResponseId, party = party_name, name = politican_clean_prop, mentioned = politican_clean, respondent_gender = gender) |>
  left_join(scores, by = "name", relationship = "many-to-one", suffix = c("", "_coded")) |>
  select(-politician) |>
  rename(politician = mentioned) |>
  mutate(politician_gender = str_to_title(politician_gender))

mention_shares <- mentions |>
  count(party, politician, sort = TRUE) |>
  mutate(share = n / sum(n), .by = party)
print(mention_shares, n = 40)

# Share of all mentions that are of the last three presidents
print(mean(mentions$politician %in% c("Donald Trump", "Joseph Biden", "Barack Obama")))

# Figure 4 and the full version in the SI
top_mentions <- slice_max(mention_shares, n, n = 25, by = party, with_ties = FALSE)
ggsave(here::here("figs", "recalled_politicians_w2.pdf"), plot_mentions(top_mentions), width = 9, height = 5)
ggsave(here::here("figs", "recalled_politicians_all_w2.pdf"), plot_mentions(mention_shares), width = 9, height = 11)

## Table 3
lm_tab3_1 <- feols(extremity ~ number_inverse, data = df_er_open_w2, se = "cluster", cluster = "ResponseId")
lm_tab3_2 <- feols(extremity ~ number_inverse*party_open_q, data = df_er_open_w2, se = "cluster", cluster = "ResponseId")

dir.create(here::here("tabs"), recursive = TRUE, showWarnings = FALSE)
etable(
  lm_tab3_1,
  lm_tab3_2,
  tex = TRUE,
  replace = TRUE,
  dict = c(
    extremity = "Ideological extremity",
    number_inverse = "Recall order (first = 1, third = 0)",
    party_open_qRepublican = "Republican"
  ),
  digits = 3,
  file = here::here("tabs", "table_3.tex")
)
print(etable(lm_tab3_1, lm_tab3_2))

# The gap with uncertainty over politicians too, and without the most-named one
print(etable(
  lm_tab3_1,
  feols(extremity ~ number_inverse, data = filter(df_er_open_w2, politican_clean_prop != "Donald Trump")),
  cluster = ~ ResponseId + politican_clean_prop
))

## Figure 6
fig_6 <- df_er_open_w2 |>
  transmute(
    ResponseId,
    extremity = extremity,
    party = party_open_q,
    partisan
  ) |>
  plot_partisanship()
ggsave(here::here("figs", "partisanship_w2.pdf"), fig_6, width = 6, height = 5)

## Table 4
lm_tab4_1 <- lmer(selected ~ extremity + (1 | ResponseId) + (1 | politicians_closed), data = df_closed_long_w2)
lm_tab4_2 <- lmer(selected ~ extremity + politician_race + recent + politician_gender + office + (1 | ResponseId) + (1 | politicians_closed), data = df_closed_long_w2)

save_closed_ended_table(
  list(lm_tab4_1, lm_tab4_2),
  c(
    "(Intercept)" = "Intercept",
    "extremity" = "Extremity",
    "recentyes" = "Contemporaneous",
    "officevice president" = "Vice president",
    "officesecretary of state" = "Secretary of state (Hillary Clinton)",
    "officerepresentative" = "House",
    "officesenator" = "Senate",
    "officegovernor" = "Governor",
    "politician_racewhite" = "Race: White",
    "politician_gendermale" = "Gender: Male"
  ),
  title = "Predicting what kinds of politicians are selected in closed-ended questions (Study 2)",
  label = "table:closed_biases",
  file = here::here("tabs", "table_4.tex")
)
print(bind_rows(
  mutate(tidy(lm_tab4_1, effects = "fixed"), model = "Model 1"),
  mutate(tidy(lm_tab4_2, effects = "fixed"), model = "Model 2")
))


# Politicians named under the wrong party, leaving aside historical and
# third-party figures and "Kennedy" (which could be either party's)
not_clearly_wrong <- c("Dwight Eisenhower", "Abraham Lincoln", "Thomas Jefferson", "Benjamin Franklin",
                       "Ross Perot", "John F. Kennedy ambiguous")
df_er_open_w2 |>
  filter(!is.na(politican_clean), party_name != party_open_q, !politican_clean %in% not_clearly_wrong) |>
  count(party_open_q, politican_clean, sort = TRUE) |>
  mutate(total = sum(n)) |>
  print()

# How often people name none or fewer than three
df_er_open_w2 |>
  distinct(ResponseId, party_open_q, politicians_open_count) |>
  summarize(none = mean(politicians_open_count == 0), fewer_than_three = mean(politicians_open_count < 3)) |>
  print()

## Gender
gender_shares <- mentions |>
  count(party, politician_gender) |>
  mutate(share = n / sum(n))
print(gender_shares)
print(prop.table(table(mentions$politician_gender)))

fig_gender <- ggplot(gender_shares, aes(politician_gender, share, fill = party)) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c(Democrat = "blue", Republican = "#f8766d")) +
  labs(x = "Gender of recalled politician", y = "Share of mentions", fill = "Party") +
  theme_bw() +
  theme(legend.position = "bottom")
ggsave(here::here("figs", "recalled_gender_w2.pdf"), fig_gender, width = 7.5, height = 5)

lm_gender <- mentions |>
  mutate(named_woman = as.integer(politician_gender == "Female")) |>
  feols(named_woman ~ respondent_gender, data = _, cluster = ~ResponseId)
etable(
  lm_gender,
  tex = TRUE,
  replace = TRUE,
  dict = c(
    named_woman = "Female politician mentioned",
    respondent_genderMale = "Respondent: Male",
    "respondent_genderNon-binary / third gender" = "Respondent: Non-binary"
  ),
  digits = 3,
  file = here::here("tabs", "table_si_gender.tex")
)
print(etable(lm_gender))

## Office
ggsave(here::here("figs", "recalled_office_w2.pdf"), plot_offices(mentions), width = 7.5, height = 4)

# State and local politicians, with and without the presidential candidates
mentions |>
  summarize(
    state_or_local_share = mean(state_or_local),
    without_candidates = mean(state_or_local & !politician %in% c("Ron DeSantis", "Nikki Haley", "Chris Christie"))
  ) |>
  print()

## Race
mentions |>
  count(party, politician_race) |>
  mutate(share = n / sum(n)) |>
  print()
