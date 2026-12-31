# 03_si.R
# Supporting Information figures and tables for Study 1 (MTurk) and Study 2 (Lucid).
# Reads data/build/study1_clean.rds and data/build/study2_analysis.rds.

library(tidyverse)
library(patchwork)
library(lme4)
library(broom.mixed)

# 1. Load built analysis datasets ---

df_w1_complete <- readRDS(here::here("data", "build", "study1_clean.rds"))
study2 <- readRDS(here::here("data", "build", "study2_analysis.rds"))
df_er_open_w2 <- study2$df_er_open_w2
df_er_closed <- study2$df_er_closed
df_er_state_open <- study2$df_er_state_open

# 2. SI 1: Number of recalled politicians ---

# Figure SI 1.1: Number of politicians recalled in open-ended questions in Study 1
fig_si_1_1 <- df_w1_complete |>
  ungroup() |>
  dplyr::select(ResponseId, party_name, politicians_open_count) |>
  distinct() |>
  ggplot(aes(x = politicians_open_count)) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  theme_bw() +
  labs(
    title = "Number of politicians recalled in the open-ended questions (Study 1)",
    y = "Proportion",
    x = "Number of politicians recalled"
  )

# Figure SI 1.2: Number of politicians recalled in open-ended questions in Study 2
fig_si_1_2 <- df_er_open_w2 |>
  dplyr::select(ResponseId, party_open_q, politicians_open_count) |>
  distinct() |>
  ggplot(aes(x = politicians_open_count)) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  theme_bw() +
  labs(
    title = "Number of recalled politicians in the open-ended question (Study 2)",
    y = "Proportion",
    x = "Number of politicians recalled"
  )

# Figure SI 1.3: Number of state and local politicians recalled in open-ended questions in Study 2
fig_si_1_3 <- df_er_state_open |>
  dplyr::select(ResponseId, party, politicians_state_open_count) |>
  distinct() |>
  ggplot(aes(x = politicians_state_open_count)) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  theme_bw() +
  labs(
    title = "Number of recalled state or local politicians in the open-ended question (Study 2)",
    y = "Proportion",
    x = "Number of state or local politicians recalled"
  )

# Figure SI 1.4: Number of politicians recalled in close-ended questions in Study 2
fig_si_1_4 <- df_er_closed |>
  dplyr::select(ResponseId, party, politicians_closed_count) |>
  distinct() |>
  ggplot(aes(x = politicians_closed_count)) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  theme_bw() +
  labs(
    title = "Number of recalled politicians in the close-ended question (Study 2)",
    y = "Proportion",
    x = "Number of politicians recalled"
  )

# Table SI 1.1: Descriptive statistics of recall in Study 2
tab_si_1_1 <- tibble::tibble(
  question = c("Open-ended national", "Open-ended state/local", "Closed-ended national"),
  n_respondent_party = c(
    nrow(distinct(df_er_open_w2, ResponseId, party_open_q)),
    nrow(distinct(df_er_state_open, ResponseId, party)),
    nrow(distinct(df_er_closed, ResponseId, party))
  ),
  mean_recalled = c(
    mean(distinct(df_er_open_w2, ResponseId, party_open_q, politicians_open_count)$politicians_open_count),
    mean(distinct(df_er_state_open, ResponseId, party, politicians_state_open_count)$politicians_state_open_count),
    mean(distinct(df_er_closed, ResponseId, party, politicians_closed_count)$politicians_closed_count)
  ),
  sd_recalled = c(
    sd(distinct(df_er_open_w2, ResponseId, party_open_q, politicians_open_count)$politicians_open_count),
    sd(distinct(df_er_state_open, ResponseId, party, politicians_state_open_count)$politicians_state_open_count),
    sd(distinct(df_er_closed, ResponseId, party, politicians_closed_count)$politicians_closed_count)
  )
)
dir.create(here::here("tabs"), recursive = TRUE, showWarnings = FALSE)
tab_si_1_1 |>
  dplyr::transmute(
    Question = question,
    `Respondent-party pairs` = n_respondent_party,
    Mean = mean_recalled,
    SD = sd_recalled
  ) |>
  knitr::kable(format = "latex", booktabs = TRUE, digits = 2) |>
  writeLines(here::here("tabs", "table_si_1_1.tex"))
print(tab_si_1_1)

# People asked about their state who named no one, under a narrow and a wide rule
state_recall <- df_er_state_open |>
  summarise(
    state_local = any(office %in% "state_local"),
    state_local_or_congress = any(office %in% c("state_local", "congress")),
    .by = ResponseId
  )
state_recall |>
  summarise(
    asked = n(),
    named_no_state_local = sum(!state_local),
    named_no_state_local_or_congress = sum(!state_local_or_congress)
  ) |>
  print()

figures <- list(
  recalled_open_proportion = fig_si_1_2,
  number_recalled_state_proportion = fig_si_1_3,
  number_politicians_closed_proportion = fig_si_1_4
)
purrr::iwalk(figures, \(figure, name) {
  ggsave(here::here("figs", paste0(name, ".pdf")), figure, width = 7.5, height = 5)
})

# 3. SI 2: Who is recalled and scaled ideology summary ---

# Table SI 2.2: Summary statistics of scaled ideology of recalled politicians
tab_si_2_2 <- bind_rows(
  df_w1_complete |>
    summarise(
      study = "Study 1 (MTurk)",
      n = sum(!is.na(recipient.cfscore.dyn_scaled_prop_comb)),
      mean_prop = mean(recipient.cfscore.dyn_scaled_prop_comb, na.rm = TRUE),
      mean_moderate = mean(recipient.cfscore.dyn_scaled_moderate_comb, na.rm = TRUE),
      mean_extreme = mean(recipient.cfscore.dyn_scaled_extreme_comb, na.rm = TRUE),
      .by = party_name
    ) |>
    filter(!is.na(party_name)),
  df_er_open_w2 |>
    summarise(
      study = "Study 2 (Lucid)",
      n = sum(!is.na(recipient.cfscore.dyn_scaled_prop_comb)),
      mean_prop = mean(recipient.cfscore.dyn_scaled_prop_comb, na.rm = TRUE),
      mean_moderate = mean(recipient.cfscore.dyn_scaled_moderate_comb, na.rm = TRUE),
      mean_extreme = mean(recipient.cfscore.dyn_scaled_extreme_comb, na.rm = TRUE),
      .by = party_open_q
    ) |>
    rename(party_name = party_open_q)
)
tab_si_2_2 |>
  dplyr::transmute(
    Study = study,
    Party = party_name,
    Mentions = n,
    `Proportional` = mean_prop,
    `Moderate bound` = mean_moderate,
    `Extreme bound` = mean_extreme
  ) |>
  knitr::kable(format = "latex", booktabs = TRUE, digits = 3) |>
  writeLines(here::here("tabs", "table_si_2_2.tex"))
print(tab_si_2_2)

# Figure SI 2.3: Office of politicians named in open-ended responses in Study 1
fig_si_2_3 <- df_w1_complete |>
  ungroup() |>
  drop_na(name, seat) |>
  add_count(seat, name = "number") |>
  ggplot(aes(x = reorder(seat, number))) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  theme_bw() +
  labs(x = "Office", y = "Proportion") +
  coord_flip()

# Figure SI 2.4: Office of politicians named in open-ended responses in Study 2
fig_si_2_4 <- df_er_open_w2 |>
  ungroup() |>
  drop_na(bonica.rid) |>
  mutate(
    seat = case_when(
      politican_clean == "Jim Danner" ~ "state:lower",
      politican_clean == "Pete Aguilar" ~ "federal:house",
      politican_clean == "Andrew Johnson" ~ "federal:president",
      politican_clean == "Ross Perot" ~ "federal:president",
      politican_clean == "Marianne Williamson" ~ "federal:president",
      .default = seat
    )
  ) |>
  drop_na(seat) |>
  add_count(seat, name = "number") |>
  ggplot(aes(x = reorder(seat, number))) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  theme_bw() +
  labs(x = "Office", y = "Proportion") +
  coord_flip()

# 4. SI 3: Alternate specifications ---

lm_5 <- lmer(
  number_inverse ~ recipient.cfscore.dyn_scaled_prop_comb + party_open_q +
    cand.gender + partisan + pol_interest_scaled + ideological_extremity_scaled +
    gender + (1 | ResponseId),
  data = df_er_open_w2
)
lm_6 <- lmer(
  recipient.cfscore.dyn_scaled_prop_comb ~ number_inverse + party_open_q +
    cand.gender + partisan + pol_interest_scaled + ideological_extremity_scaled +
    gender + (1 | ResponseId),
  data = df_er_open_w2
)

print(bind_rows(
  mutate(tidy(lm_5, effects = "fixed"), model = "Recall order (inverse)"),
  mutate(tidy(lm_6, effects = "fixed"), model = "Ideology (scaled)")
))
