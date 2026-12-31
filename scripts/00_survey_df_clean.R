# Title:   qualtrics.R
# Date:    2023-12-15
# Author:  Daniel Weitzel
# Email:   daniel.weitzel@colostate.edu
# Purpose: Collect data from Qualtrics and prepare it for analysis 

# Working directory and libraries
library(tidyverse)

source(here::here("R", "dime.R"))
source(here::here("R", "answers.R"))

set.seed(20230101L)
dir.create(here::here("data", "build"), recursive = TRUE, showWarnings = FALSE)


scores <- readRDS(here::here("data", "build", "politicians.rds")) |>
  filter(study == 2)

answers <- read_answers(2)

# What we know about each politician, by the name each question uses
df_politician_info <- scores |>
  dplyr::select(name, politician, cfscore, party_name = party, politician_gender, politician_race, office, recent, state_or_local)

cfscores <- deframe(dplyr::select(scores, name, cfscore))
by_name <- transmute(scores, politician = name, cfscore)
clintons <- by_extremity(by_name, c("Bill Clinton", "Hillary Clinton, unambiguous"))
bushes <- by_extremity(by_name, c("George W Bush, unambiguous", "George HW Bush"))

## Load the data
## Process the survey data so it's ready for analysis (remove text, make vars numeric etc)
df_er_clean <- read_csv("data/lucid/er2_lucid_jan2023.csv") |> 
  dplyr::select(-c(RecipientLastName:ExternalReference)) |> 
 # filter(Q1.1 != "I do not agree") |> 
  mutate(Q4.1_1 = str_squish(Q4.1_1),
         Q4.1_2 = str_squish(Q4.1_2),
         passed_ac = ifelse(Q4.1_1 == "Extremely interested" &
                              Q4.1_2 == "Very interested", TRUE, FALSE),
         partisan = ifelse(str_detect(Q2.4, "Republic"), "Republican",
                           ifelse(str_detect(Q2.4, "Democrat"), "Democrat", NA)),
         partisan = ifelse(Q2.1 == "Democrat", "Democrat",
                           ifelse(Q2.1 == "Republican", "Republican", partisan)),
         pol_interest = as.numeric(str_remove_all(Q2.5_1,"Passionately interested |Not at all interested ")))  |> 
  filter(passed_ac == TRUE)

## Reduce to only the vars with data about the participants we need
df_er_participants <-
  df_er_clean |> 
  dplyr::select(-c(Q5.1_1:Q5.1_3, Q6.1_1:Q6.1_3, 
                   Q5.2_71:Q5.2_85, Q6.2_37:Q6.2_52, 
                   contains("_DO_"))) |> 
  mutate(ideology_self = ifelse(Q3.1_1 == "Very conservative", 6,
                                ifelse(Q3.1_1 == "Conservative", 5,
                                       ifelse(Q3.1_1 == "Somewhat conservative", 4,
                                              ifelse(Q3.1_1 == "Moderate", 3,
                                                     ifelse(Q3.1_1 == "Somewhat liberal", 2,
                                                            ifelse(Q3.1_1 == "Liberal", 1,
                                                                   ifelse(Q3.1_1 == "Very liberal", 0, NA))))))),
         gender = Q7.4,
         pol_interest_scaled = scale(pol_interest),
         ideological_extremity_scaled = scale(abs(ideology_self-3)))

## Process the open text responses. 
df_er_open_w2 <- 
  df_er_clean |> 
  dplyr::select(ResponseId, Q5.1_1:Q5.1_3, Q6.1_1:Q6.1_3) |> 
  pivot_longer(cols = -ResponseId,
               names_to = "question_open",
               values_to = "politicians_open") |> 
  separate(question_open, into = c("question_stem", "number"), sep = "_", remove = FALSE) |> 
  mutate(party_open_q = ifelse(str_detect(question_open, "5"), "Democrat", "Republican")) |> 
  group_by(ResponseId, question_stem) |> 
  mutate(number = as.numeric(number),
        politicians_open_lower = str_to_lower(politicians_open)) |> 
  ungroup() |> 
  left_join(answers, by = c(politicians_open_lower = "answer", party_open_q = "party_asked"), relationship = "many-to-one") |>
  rename(politican_clean = name) |>
  left_join(dplyr::select(df_politician_info, name, party_name), by = c(politican_clean = "name"), relationship = "many-to-one") |> 
  # Politicians named under the other party do not count
  mutate(politican_clean_count = if_else(party_name == party_open_q, politican_clean, NA)) |>
  group_by(ResponseId, question_stem) |> 
  mutate(number = as.numeric(number),
         politicians_open_count = sum(!is.na(politican_clean_count))) |> 
  ungroup() |> 
  dplyr::select(-question_stem) |> 
  group_by(politicians_open_lower) |> 
  add_count(politicians_open) |>
  ungroup() |>
  left_join(df_er_participants) |> 
  mutate(partisan_type = ifelse(partisan == party_open_q, "Copartisan", "Outpartisan"),
         partisan_type = ifelse(is.na(partisan_type), "Independent/Other", partisan_type)) |>
  mutate(allocate_ambiguous(politican_clean_count, list(
    "George W Bush, ambiguous" = bushes,
    "Hillary Clinton, ambiguous" = clintons
  ))) |>
  rename(politican_clean_prop = prop, politican_clean_moderate = moderate, politican_clean_extreme = extreme)
stopifnot(all(na.omit(df_er_open_w2$politican_clean) %in% scores$name))

## Process the closed responses and merge the other data with that 
df_er_closed <-
  df_er_clean |> 
  dplyr::select(ResponseId, Q5.2_71:Q5.2_85, Q6.2_37:Q6.2_52) |> 
  pivot_longer(cols = -ResponseId,
               names_to = "question_closed",
               values_to = "politicians_closed") |> 
  separate(question_closed, into = c("question_stem", "number"), sep = "_", remove = FALSE) |> 
  mutate(party = ifelse(question_stem == "Q5.2", "dem", "rep"),
         number = as.numeric(number),
         number = ifelse(party == "dem", number-70, number-36)) |> 
  group_by(ResponseId, question_stem) |> 
  mutate(politicians_closed_count = sum(!is.na(politicians_closed))) |> 
  ungroup() |> 
  #unite("party_closed", c(party_closed, number), sep = "_", remove = FALSE) |> 
  dplyr::select(-question_stem) |>
  #drop_na(politicians_closed) |> 
  left_join(df_politician_info, by = c(politicians_closed = "name"), relationship = "many-to-one") |> 
  left_join(df_er_participants)

## Issues
df_er_issues_open <-
  df_er_clean |>
  filter(experiment == "issue") |>
  dplyr::select(ResponseId, Q9.1_1:Q9.1_3,Q10.1_1:Q10.1_3) |> 
  pivot_longer(cols = -ResponseId,
               names_to = "question_open",
               values_to = "issues_open") |>
  separate(question_open, into = c("question_stem", "number"), sep = "_", remove = FALSE) |>
  # Q9.1 = Republican Party issues, Q10.1 = Democratic Party issues (see extreme_recall.docx)
  mutate(party = ifelse(str_starts(question_open, "Q10"), "dem", "rep")) |> 
  group_by(ResponseId, question_stem) |> 
  mutate(number = as.numeric(number),
         issues_open_count = sum(!is.na(issues_open))) |> 
  ungroup() |> 
  #unite("party_open", c(party_open, number), sep = "_", remove = FALSE) |> 
  dplyr::select(-question_stem) |> 
  left_join(df_er_participants)



## State and local politicians
# Half the respondents were asked; the rest got the issue questions instead.
# Each answer is coded by hand for the respondent's own state (from ZIP code).
# Politicians are classified by the office they held in January 2024 or, if none,
# last held or ran for. Former governors always count for the state they governed,
# so Mitt Romney is a state politician in Massachusetts but not in Utah:
#   state_local   state, county or city office, or state party post
#   congress      Congress, from that state
#   other_state   state or local politician from somewhere else
#   national      presidents, cabinet, and Congress from other states
#   unidentified  could not be matched to a politician
#   non_answer    "none", "not sure", jokes and keyboard mashing
state_codes <- read_csv("data/politicians/state_politicians_coded.csv", show_col_types = FALSE)

df_er_state_open <-
  df_er_clean |>
  filter(experiment == "state") |>
  dplyr::select(ResponseId, Q11.1_1:Q11.1_3, Q12.1_1:Q12.1_3) |>
  pivot_longer(cols = -ResponseId,
               names_to = "question_open",
               values_to = "politicians_state_open") |>
  # Q11.1 = Republican Party in state, Q12.1 = Democratic Party in state (see extreme_recall.docx)
  mutate(party = ifelse(str_starts(question_open, "Q12"), "dem", "rep"),
         number = as.numeric(str_extract(question_open, "[0-9]$")),
         entry = str_to_lower(str_squish(politicians_state_open))) |>
  left_join(state_codes, by = c("ResponseId", "entry"), relationship = "many-to-one") |>
  group_by(ResponseId, party) |>
  mutate(politicians_state_open_count = n_distinct(entry[office %in% "state_local"])) |>
  ungroup() |>
  left_join(df_er_participants, by = "ResponseId")
stopifnot(!anyNA(df_er_state_open$office[!is.na(df_er_state_open$entry)]))


rm(state_codes,
   df_politician_info, by_name)

saveRDS(
  list(
    df_er_clean = df_er_clean,
    df_er_participants = df_er_participants,
    df_er_open_w2 = df_er_open_w2,
    df_er_closed = df_er_closed,
    df_er_issues_open = df_er_issues_open,
    df_er_state_open = df_er_state_open
  ),
  here::here("data", "build", "study2_clean.rds"),
  compress = FALSE
)

