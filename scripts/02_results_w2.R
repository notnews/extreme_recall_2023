# Study 2

# Libraries
library("tidyverse")
library("readxl")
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
  ungroup()


df_attributes <- read_excel("data/politicians/politicians_attributes.xlsx") |> 
  drop_na(bonica.rid) |> 
  mutate(
    # Both were in the Senate at the time of the survey
    recency = if_else(name %in% c("Mitt Romney", "Lindsey Graham"), "recent", recency),
    # Hispanic politicians count as non-white, as in the shares for Congress
    race_ethnicity = if_else(name == "Ted Cruz", "NW", race_ethnicity)
  ) |>
  dplyr::select(name, race_ethnicity, recency, most_recent_office)

df_selected <- 
  df_er_closed |> 
  drop_na(politicians_closed) |> 
  transmute(politicians_closed, ResponseId, selected = 1)

# Listed politicians with a score, which leaves out Kennedy and Nixon
df_long <-
  df_er_closed |> 
  drop_na(cfscore) |> 
  mutate(party_name = if_else(party == "dem", "Democrat", "Republican")) |>
  distinct(politicians_closed, party_name, seat, cand.gender, cfscore) |>
  mutate(extremity = scale_extremity(cfscore, party_name),
         cand.gender = if_else(politicians_closed == "Greg Abbott", "M", cand.gender))

df_closed_long_w2 <- 
  crossing(df_long, distinct(df_er_closed, ResponseId)) |> 
  left_join(df_selected, by = c("politicians_closed", "ResponseId")) |> 
  mutate(selected = replace_na(selected, 0)) |> 
  left_join(df_attributes, by = c(politicians_closed = "name")) |> 
  left_join(df_er_participants) |> 
  mutate(most_recent_office_f = as.factor(most_recent_office),
         most_recent_office_f = relevel(most_recent_office_f, ref = "president"))

rm(df_long, df_selected, df_attributes)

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
  transmute(
    ResponseId,
    party = party_name,
    politician = politican_clean,
    seat,
    respondent_gender = gender,
    politician_gender = case_when(
      politican_clean_prop == "Bill Clinton" ~ "Male",
      politican_clean %in% c(
        "Janet Mills", "Ronna Mcdaniel", "Maura Healey", "Condoleezza Rice", "Sarah Huckabee Sanders",
        "Kristina Karamo", "Tony Mccombie", "Nicole Beus Harris"
      ) ~ "Female",
      cand.gender == "F" ~ "Female",
      # DIME has no gender for the rest, all men
      .default = "Male"
    ),
    race_ethnicity
  )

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
  plot_partisanship(center = 0.8)
ggsave(here::here("figs", "partisanship_w2.pdf"), fig_6, width = 6, height = 5)

## Table 4
lm_tab4_1 <- lmer(selected ~ extremity + (1 | ResponseId) + (1 | politicians_closed), data = df_closed_long_w2)
lm_tab4_2 <- lmer(selected ~ extremity + race_ethnicity + recency + cand.gender + most_recent_office_f + (1 | ResponseId) + (1 | politicians_closed), data = df_closed_long_w2)

save_closed_ended_table(
  list(lm_tab4_1, lm_tab4_2),
  c(
    "(Intercept)" = "Intercept",
    "extremity" = "Extremity",
    "recencyrecent" = "Contemporaneous",
    "most_recent_office_fvice president" = "Vice president",
    "most_recent_office_fsec. of state" = "Secretary of state (Hillary Clinton)",
    "most_recent_office_fhouse" = "House",
    "most_recent_office_fsenate" = "Senate",
    "most_recent_office_fgovernor" = "Governor",
    "race_ethnicityW" = "Race: White",
    "cand.genderM" = "Gender: Male"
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
fig_office <- mentions |>
  drop_na(seat) |>
  count(seat) |>
  mutate(share = n / sum(n)) |>
  ggplot(aes(share, reorder(seat, share))) +
  geom_col() +
  scale_x_continuous(labels = scales::percent) +
  labs(x = "Share of mentions", y = "Office") +
  theme_bw()
ggsave(here::here("figs", "recalled_office_w2.pdf"), fig_office, width = 7.5, height = 4)

# State and local politicians, with and without the presidential candidates. Mike Pence's
# last DIME race is for governor, but he was vice president. Chris Christie's last
# DIME race is for president, but his last office was governor.
mentions |>
  mutate(state_local = (str_detect(coalesce(seat, ""), "^(state|local)") & politician != "Mike Pence") |
    politician == "Chris Christie") |>
  summarize(
    state_local_share = mean(state_local),
    without_candidates = mean(state_local & !politician %in% c("Ron DeSantis", "Nikki Haley", "Chris Christie"))
  ) |>
  print()

## Race
black_moc <- c("Kweisi Mfume", "Eleanor Holmes-Norton", "Maxine Waters", "Sanford Bishop", 
               "Jim Clyburn", "Eddie Bernice Johnson", "Bobby Rush", "Bobby Scott", 
               "Bennie Thompson", "Sheila Jackson Lee", "Danny Davis", "Gregory Meeks",
               "Barbara Lee", "David Scott", "G.K. Butterfield", "Emanuel Cleaver",
               "Al Green", "Gwen Moore", "Yvette Clarke", "Hank Johnson", "Andre Carson",
               "Karen Bass", "Cedric Richmond", "Terri Sewell", "Frederica Wilson", 
               "Donald Payne", "Joyce Beatty", "Hakeem Jeffries", "Marc Veasey",
               "Robin Kelly", "Alma Adams", "Bonnie Watson Coleman", "Brenda Lawrence", 
               "Stacey Plaskett", "Dwight Evans", "Donald McEachin", "Anthony Brown",
               "Val Demings", "Al Lawson", "Lisa Blunt Rochester", "Joe Neguse", 
               "Jahana Hayes", "Lucy McBath", "Lauren Underwood", "Ayanna Pressley",
               "Ilhan Omar", "Steven Horsford", "Antonio Delgado", "Colin Allred", 
               "Kweisi Mfume", "Byron Donalds", "Cori Bush", "Ritchie Torres", 
               "Jamaal Bowman", "Mondaire Jones", "Burgess Owens", "Marilyn Strickland",
               "Nikema Williams", "Shontel Brown", "Cory Booker", "Condoleezza Rice", "Herman Cain", "Raphael Warnock", "Cheikh Taylor", "Kristina Karamo", 
               "Tim Scott", "Jaime Harrison", "Ben Carson", "Hakeem Jeffries")

latino_moc <- c("Adriano Espaillat", "Alexandria Ocasio Cortez", "Andrea Salinas", "Darren Soto", 
                "Delia Ramirez", "Gabe Vasquez", "Grace Napolitano", "Greg Casar", 
                "Gregorio Kilili Camacho Sablan", "Henry Cuellar", "Jesus Garcia", 
                "Jim Costa", "Jimmy Gomez", "Joaquin Castro", "Juan Vargas", 
                "Linda Sánchez", "Lori Trahan", "Lou Correa", "Marie Gluesenkamp Perez", 
                "Maxwell Alejandro Frost", "Mike Levin", "Nanette Diaz Barragan",
                "Norma Torres", "Nydia Velazquez", "Pete Aguilar", "Raul Ruiz",
                "Raul Grijalva", "Ritchie Torres", "Robert Garcia", "Bob Menendez", "Robert Menendez", 
                "Ruben Gallego", "Salud Carbajal", "Sylvia Garcia", "Teresa Leger Fernandez", 
                "Tony Cardenas", "Veronica Escobar", "Vicente Gonzalez", "Yadira Caraveo", "George Santos",
                "Alex Padilla", "Ted Cruz", "Marco Rubio", "Ben Ray Lujan", "Catherine Cortez Masto", "Robert Menendez")

asian_moc <- c("Andy Kim", "Jill Tokuda", "Kai Kahele", "Marilyn Strickland", "Michelle Steel", 
               "Shri Thanedar", "Stephanie Bice", "TJ Cox", "Young Kim", "Colleen Hanabusa", 
               "Bobby Scott", "Daniel Akaka", "Steve Austria", "Ami Bera", "Joseph Cao", 
               "Judy Chu", "Hansen Clarke", "Charles Djou", "Tammy Duckworth", "Mervyn Dymally", 
               "John Ensign", "Tulsi Gabbard", "Colleen Hanabusa", "Mazie Hirono", "Mike Honda", 
               "Pramila Jayapal", "Bobby Jindal", "Ro Khanna", "Jay Kim", "Raja Krishnamoorthi", 
               "Ted Lieu", "Bob Matsui", "Doris Matsui", "Spark Matsunaga", "Grace Meng",
               "Norman Mineta", "Patsy Mink", "Patsy Mink", "Stephanie Murphy", "Pat Saiki", 
               "Mark Takai", "Mark Takano", "David Wu", "Vivek Ramaswamy")

mentions |>
  mutate(
    white = !politician %in% c(black_moc, latino_moc, asian_moc) &
      coalesce(race_ethnicity == "W", TRUE)
  ) |>
  count(party, white) |>
  mutate(share = n / sum(n)) |>
  print()
