# Study 1 files 

# Libraries
library("tidyverse")
library("rio")
library("patchwork")
library("scales")
library("fixest")
library("lmerTest")
library("broom.mixed")

source(here::here("R", "tables.R"))
source(here::here("R", "figures.R"))

set.seed(20230101L)
dir.create(here::here("data", "build"), recursive = TRUE, showWarnings = FALSE)

# Loading the data
w1_state_politicians <- c("chris christie","jeb bush", "jerry brown", "jon huntsman", 
                          "michael bloomberg", "michael steele", "mitch daniels", "jack dorgan", 
                          "sarah palin", "nikki haley","rick perry", "rick scott", "ron cuccinelli",
                          "scott walker","Terry McAuliffe","wendy davis",
                          "martin o'malley", "rahm emanuel", "steve sweeney",
                          "bobby jindal", "john kasich")

bill    <- c("bill clinton", "pres. clinton", "president clinton")
hillary <- c("hilary clinton", "hillary clinton", "hillary", "hilliary clinton", "hillary cliton", "hiliary clinton", "hillary rodham clinton", "hillary cllinton")
clinton <- c("clinton", "klinton", "clintony")
jeb     <- c("jeb bush","bush's brother")
bush <- c("president bush", "george bush", "bush")
gwb  <- c("w. bush", "president george bush (jr)", "president george bush (2nd one)", 
          "george wbush", "george w. bush", "george w bush", "george bush jr.", 
          "george bush jr", "george bush ii", "bush junior", "bush jr.", 
          "bush jr", "bush 2")
ghwb <- c("george hw bush", "george h.w. bush", "george h. w. bush", 
          "george h. bush", "george h w bush", "george bush, sr.", 
          "george bush, senior", "george bush sr.", "g hw bush", "bush sr", 
          "bush senior")


df_clean_names  <- import("data/turk/clean_names.dta") |> 
  dplyr::select(uniqid, dem_ex_mc, rep_ex_mc) |> 
  mutate(dem_ex_mc = ifelse(dem_ex_mc == "", NA, dem_ex_mc), 
         rep_ex_mc = ifelse(rep_ex_mc == "", NA, rep_ex_mc)) |> 
  filter(!is.na(dem_ex_mc) & !is.na(rep_ex_mc))


df_names_scores <- import("data/turk/names_scores.dta")
df_missing_names <- read_csv("data/politicians/wave1_politicians - wave1_names.csv") |> 
  drop_na(politician_as_entered) |> 
  dplyr::select(-recall_party) |> 
  distinct()

df_missing_cf <- read_csv("data/politicians/w1_missing_cf_scores.csv") |> 
  rename(cfscore_new = cfscore,
         recipient.cfscore.dyn_new = recipient.cfscore.dyn,
         dwnom1_new = dwnom1,
         dwnom2_new = dwnom2,
         seat_new = seat)

df_w1_seats <- read_csv("data/politicians/w1_seats.csv") |>  
  rename(seat = seat_new)

df_w1       <- import("data/turk/cleansurvey.dta") |> 
  rename(recipient.cfscore.dyn = cfscoresdyn, 
         ResponseId = uniqid) |> 
  mutate(party_name = ifelse(recall_party == "dem", "Democrat", 
                             ifelse(recall_party == "rep", "Republican", NA)))


df_w1_politician <- 
  df_w1 |> 
  dplyr::select(ResponseId, recall_party, recall_order, name, dem_ex_1:rep_ex_3, 
                recall_rating:recipient.cfscore.dyn, exec:party_name)

df_w1_survey <- 
  df_w1 |> 
  dplyr::select(-c(recall_party, recall_order, name, dem_ex_1:rep_ex_3, 
                   recall_rating:recipient.cfscore.dyn, exec:party_name)) |> 
  distinct()


df_matched_names <-
  df_w1 |> 
  dplyr::select(dem_ex_1:rep_ex_3) |> 
  distinct() |> 
  pivot_longer(cols = everything(),
               #cols = -c(ResponseId),
               names_to = "question",
               values_to = "politician_as_entered") |> 
  separate(question, into = c("party", "drop", "number")) |> 
  mutate(number = as.numeric(number),
         politician_as_entered = ifelse(politician_as_entered == "", NA, politician_as_entered),
         politician_as_entered = str_squish(politician_as_entered)) |>
  drop_na(politician_as_entered) |> 
  dplyr::select(politician_as_entered) |> 
  distinct() |> 
  left_join(df_missing_names) 



df_w1_complete <- 
  df_w1 |> 
  dplyr::select(ResponseId, dem_ex_1:rep_ex_3) |> 
  distinct() |> 
  pivot_longer(cols = -c(ResponseId),
               names_to = "question",
               values_to = "politician_as_entered") |> 
  separate(question, into = c("party", "drop", "number"))  |> 
  mutate(number = as.numeric(number),
         politician_as_entered = ifelse(politician_as_entered == "", NA, politician_as_entered),
         politician_as_entered = str_squish(politician_as_entered)) |> 
  left_join(df_matched_names) |> 
  rename(name = name_cleaned,
         recall_order = number,
         recall_party = party) |> 
  left_join(df_w1_politician) |> 
  dplyr::select(-c(dem_ex_1:rep_ex_3)) |> 
  group_by(recall_party, name) |> 
  fill(cfscore,dwnom1,dwnom2,recipient.cfscore.dyn, exec, gov, leg, legleader,
       .direction = "updown")  |> 
  group_by(name) |> 
  add_count(recall_party, name = "subtotal") |> 
  distinct() |> 
  add_count(name = "total") |> 
  mutate(name = ifelse(total > 1 & subtotal != max(subtotal), NA, name),
         name = ifelse(name == "harry truman" & recall_party == "rep", NA, name),
         # Republican senators no one named under the Republican question
         name = ifelse(name %in% c("chuck hagel", "orin hatch") & recall_party == "dem", NA, name)) |> 
  dplyr::select(-c(subtotal, total)) |> 
  left_join(df_missing_cf) |> 
  ungroup() |> 
  mutate(party_name_new = ifelse(is.na(party_name) & recall_party == "dem", "Democrat",
                                 ifelse(is.na(party_name) & recall_party == "rep", "Republican", NA)),
         party_name = coalesce(party_name, party_name_new),
         cfscore = coalesce(cfscore, cfscore_new),
         dwnom1 = as.numeric(dwnom1),
         dwnom2 = as.numeric(dwnom2),
         dwnom1 = coalesce(dwnom1, dwnom1_new),
         dwnom2 = coalesce(dwnom2, dwnom2_new),
         recipient.cfscore.dyn = coalesce(recipient.cfscore.dyn, recipient.cfscore.dyn_new),
         # First named = 1, third = 0
         number_inverse = (3 - recall_order) / 2) |> 
  dplyr::select(-c(ends_with("_new"), drop)) |> 
  left_join(df_w1_survey) |> 
  group_by(ResponseId, recall_party) |>
  mutate(politicians_open_count = sum(!is.na(name)),
         state_politician = name %in% w1_state_politicians) |>
  ungroup() |>
  mutate(
    name = ifelse(name %in% jeb, "jeb bush", name),
    cfscore = ifelse(name %in% jeb, 0.919, cfscore),
    recipient.cfscore.dyn = ifelse(name %in% jeb, 0.948, recipient.cfscore.dyn),
    clinton_assign = ifelse(
      politician_as_entered %in% clinton,
      sample(c("bill", "hillary"), size = n(), replace = TRUE, prob = c(0.485, 0.515)),
      NA_character_
    ),
    bush_assign = ifelse(
      politician_as_entered %in% bush,
      sample(c("w", "hw"), size = n(), replace = TRUE, prob = c(0.758, 0.242)),
      NA_character_
    ),
    # `name` is missing when the politician belongs to the other party. Keep it
    # missing, or the raw text below would score a Clinton as a Republican.
    name_extreme = case_when(
      is.na(name) ~ NA_character_,
      politician_as_entered %in% clinton ~ "hillary clinton",
      politician_as_entered %in% bill ~ "bill clinton",
      politician_as_entered %in% hillary ~ "hillary clinton",
      politician_as_entered %in% bush ~ "george h. w. bush",
      politician_as_entered %in% ghwb ~ "george h. w. bush",
      politician_as_entered %in% gwb ~ "george w bush",
      .default = name
    ),
    name_moderate = case_when(
      is.na(name) ~ NA_character_,
      politician_as_entered %in% clinton ~ "bill clinton",
      politician_as_entered %in% bill ~ "bill clinton",
      politician_as_entered %in% hillary ~ "hillary clinton",
      politician_as_entered %in% bush ~ "george w bush",
      politician_as_entered %in% ghwb ~ "george h. w. bush",
      politician_as_entered %in% gwb ~ "george w bush",
      .default = name
    ),
    name_prop = case_when(
      is.na(name) ~ NA_character_,
      clinton_assign == "bill" ~ "bill clinton",
      clinton_assign == "hillary" ~ "hillary clinton",
      politician_as_entered %in% bill ~ "bill clinton",
      politician_as_entered %in% hillary ~ "hillary clinton",
      bush_assign == "w" ~ "george w bush",
      bush_assign == "hw" ~ "george h. w. bush",
      politician_as_entered %in% ghwb ~ "george h. w. bush",
      politician_as_entered %in% gwb ~ "george w bush",
      .default = name
    ),
    cfscore_prob = case_when(
      name_prop == "bill clinton" ~ -0.8249882,
      name_prop == "hillary clinton" ~ -1.1018933,
      name_prop == "george w bush" ~ 0.9224605,
      name_prop == "george h. w. bush" ~ 0.9920000,
      .default = cfscore
    ),
    cfscore_moderate = case_when(
      name_moderate == "bill clinton" ~ -0.8249882,
      name_moderate == "hillary clinton" ~ -1.1018933,
      name_moderate == "george w bush" ~ 0.9224605,
      name_moderate == "george h. w. bush" ~ 0.9920000,
      .default = cfscore
    ),
    cfscore_extreme = case_when(
      name_extreme == "bill clinton" ~ -0.8249882,
      name_extreme == "hillary clinton" ~ -1.1018933,
      name_extreme == "george w bush" ~ 0.9224605,
      name_extreme == "george h. w. bush" ~ 0.9920000,
      .default = cfscore
    ),
    recipient.cfscore.dyn_prob = case_when(
      name_prop == "bill clinton" ~ -0.6689523,
      name_prop == "hillary clinton" ~ -0.9435650,
      name_prop == "george w bush" ~ 0.8344688,
      name_prop == "george h. w. bush" ~ 1.3020000,
      .default = recipient.cfscore.dyn
    ),
    recipient.cfscore.dyn_moderate = case_when(
      name_moderate == "bill clinton" ~ -0.6689523,
      name_moderate == "hillary clinton" ~ -0.9435650,
      name_moderate == "george w bush" ~ 0.8344688,
      name_moderate == "george h. w. bush" ~ 1.3020000,
      .default = recipient.cfscore.dyn
    ),
    recipient.cfscore.dyn_extreme = case_when(
      name_extreme == "bill clinton" ~ -0.6689523,
      name_extreme == "hillary clinton" ~ -0.9435650,
      name_extreme == "george w bush" ~ 0.8344688,
      name_extreme == "george h. w. bush" ~ 1.3020000,
      .default = recipient.cfscore.dyn
    )
  ) |>
  mutate(recipient.cfscore.dyn_scaled1 = ifelse(party_name == "Democrat", recipient.cfscore.dyn, NA),
         recipient.cfscore.dyn_scaled2 = ifelse(party_name == "Republican", recipient.cfscore.dyn, NA),
         recipient.cfscore.dyn_scaled_comb = coalesce(abs(recipient.cfscore.dyn_scaled1), recipient.cfscore.dyn_scaled2),
         recipient.cfscore.dyn_scaled_comb = rescale(recipient.cfscore.dyn_scaled_comb),
         recipient.cfscore.dyn_scaled1 = rescale(abs(recipient.cfscore.dyn_scaled1)),
         recipient.cfscore.dyn_scaled2 = rescale(recipient.cfscore.dyn_scaled2),
         recipient.cfscore.dyn_scaled = coalesce(recipient.cfscore.dyn_scaled1, recipient.cfscore.dyn_scaled2),
         recipient.cfscore.dyn_scaled_prop_1 = ifelse(party_name == "Democrat", recipient.cfscore.dyn_prob, NA),
         recipient.cfscore.dyn_scaled_prop_2 = ifelse(party_name == "Republican", recipient.cfscore.dyn_prob, NA),
         recipient.cfscore.dyn_scaled_moderate_1 = ifelse(party_name == "Democrat", recipient.cfscore.dyn_moderate, NA),
         recipient.cfscore.dyn_scaled_moderate_2 = ifelse(party_name == "Republican", recipient.cfscore.dyn_moderate, NA),
         recipient.cfscore.dyn_scaled_extreme_1 = ifelse(party_name == "Democrat", recipient.cfscore.dyn_extreme, NA),
         recipient.cfscore.dyn_scaled_extreme_2 = ifelse(party_name == "Republican", recipient.cfscore.dyn_extreme, NA),
         recipient.cfscore.dyn_scaled_prop_comb = coalesce(abs(recipient.cfscore.dyn_scaled_prop_1), recipient.cfscore.dyn_scaled_prop_2),
         recipient.cfscore.dyn_scaled_prop_comb = rescale(recipient.cfscore.dyn_scaled_prop_comb),
         recipient.cfscore.dyn_scaled_extreme_comb = coalesce(abs(recipient.cfscore.dyn_scaled_extreme_1), recipient.cfscore.dyn_scaled_extreme_2),
         recipient.cfscore.dyn_scaled_extreme_comb = rescale(recipient.cfscore.dyn_scaled_extreme_comb),
         recipient.cfscore.dyn_scaled_moderate_comb = coalesce(abs(recipient.cfscore.dyn_scaled_moderate_1), recipient.cfscore.dyn_scaled_moderate_2),
         recipient.cfscore.dyn_scaled_moderate_comb = rescale(recipient.cfscore.dyn_scaled_moderate_comb)) |>
  dplyr::select(-c(recipient.cfscore.dyn_scaled1,recipient.cfscore.dyn_scaled2, 
                   recipient.cfscore.dyn_scaled_prop_1,recipient.cfscore.dyn_scaled_prop_2,
                   recipient.cfscore.dyn_scaled_moderate_1, recipient.cfscore.dyn_scaled_moderate_2,
                   recipient.cfscore.dyn_scaled_extreme_1, recipient.cfscore.dyn_scaled_extreme_2,
                   bush_assign, clinton_assign)) |> 
  left_join(df_w1_seats)

saveRDS(df_w1_complete, here::here("data", "build", "study1_clean.rds"), compress = FALSE)

# Clean up
rm(df_w1, df_w1_politician, df_w1_survey,df_missing_cf,
   df_matched_names, df_missing_names, df_names_scores, df_clean_names,
   bill, hillary, clinton, jeb, bush, ghwb, gwb)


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
mention_shares |>
  filter(str_to_lower(politician) %in% str_to_lower(w1_state_politicians)) |>
  mutate(share = n / sum(mention_shares$n), politicians = n(), total = sum(n), total_share = sum(share)) |>
  print(n = 20)

# Figure 1 and the full version in the SI
top_mentions <- slice_max(mention_shares, n, n = 20, by = party, with_ties = FALSE)
ggsave(here::here("figs", "recalled_politicians_w1.pdf"), plot_mentions(top_mentions), width = 9, height = 4.5)
ggsave(here::here("figs", "recalled_politicians_all_w1.pdf"), plot_mentions(mention_shares), width = 9, height = 11)

## Table 1
lm_1_1 <- feols(recipient.cfscore.dyn_scaled_prop_comb ~ number_inverse, data = df_w1_complete, se = "cluster", cluster = "ResponseId")
lm_1_2 <- feols(recipient.cfscore.dyn_scaled_prop_comb ~ number_inverse + party_name*number_inverse, data = df_w1_complete, se = "cluster", cluster = "ResponseId")


dir.create(here::here("tabs"), recursive = TRUE, showWarnings = FALSE)
etable(
  lm_1_1,
  lm_1_2,
  tex = TRUE,
  replace = TRUE,
  dict = c(
    recipient.cfscore.dyn_scaled_prop_comb = "Ideological extremity",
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
  feols(recipient.cfscore.dyn_scaled_prop_comb ~ number_inverse, data = filter(df_w1_complete, name_prop != "barack obama")),
  cluster = ~ ResponseId + name_prop
))


# Politicians clearly named under the wrong party. The entries were read by hand,
# because a cleared name can also be a non-answer or a non-politician.
wrong_party <- list(
  dem = c("bush", "cantor", "chris christie", "chuck hegel", "john boehner",
          "newt gingrich", "nixon", "orin hatch", "rand paul", "ron paul"),
  rep = c("barrac obama", "biden", "bill clinton", "harry reid", "harry truman", "hillary",
          "jimmy carter", "john kerry", "kerry", "nancy pelosi", "obama")
)
df_w1_complete |>
  summarize(wrong_party = sum(is.na(name) & (
    (recall_party == "dem" & politician_as_entered %in% wrong_party$dem) |
      (recall_party == "rep" & politician_as_entered %in% wrong_party$rep)))) |>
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

df_closed_merge <- read_csv("data/turk/politicians_closed_ended.csv") |> 
  rename(politician = name_of_politician)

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
  left_join(df_closed_merge) |> 
  mutate(most_recent_office_f = as.factor(position),
         most_recent_office_f = relevel(most_recent_office_f, ref = "President"))


saveRDS(df_closed_longformat_w1, here::here("data", "build", "study1_closed.rds"), compress = FALSE)

## Longform analysis
lm_1_null <- lm(selected ~ 1, data = df_closed_longformat_w1)
print(summary(lm_1_null))

lm_1 <- lmer(selected ~ extremity + (1 | ResponseId) + (1 | politician), data = df_closed_longformat_w1)
lm_2 <- lmer(selected ~ extremity + recent + race + gender + most_recent_office_f + (1 | ResponseId) + (1 | politician), data = df_closed_longformat_w1)
# Kennedy and Roosevelt have no extremity score, so estimate recency without it too
lm_3 <- lmer(selected ~ recent + race + gender + most_recent_office_f + (1 | ResponseId) + (1 | politician), data = df_closed_longformat_w1)

save_closed_ended_table(
  list(lm_1, lm_2, lm_3),
  c(
    "(Intercept)" = "Intercept",
    "extremity" = "Extremity",
    "recentrecent" = "Contemporaneous",
    "most_recent_office_fVice President" = "Vice president",
    "most_recent_office_fRepresentative" = "House",
    "most_recent_office_fSenator" = "Senate",
    "most_recent_office_fGovernor" = "Governor",
    "racew" = "Race: White",
    "genderm" = "Gender: Male"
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
    extremity = recipient.cfscore.dyn_scaled_prop_comb,
    party = party_name,
    partisan = if_else(pship %in% c("Democrat", "Republican"), pship, NA)
  ) |>
  plot_partisanship(center = 0.5)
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

328/(328+55+9+2)
# 0.8324873