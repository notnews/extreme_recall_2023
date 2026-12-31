# Study 2

# Libraries
library("tidyverse")
library("readxl")
library("patchwork")
library("fixest")
library("scales")
library("lme4")
library("broom.mixed")

source(here::here("R", "tables.R"))

# Source the data file
source("scripts/00_survey_df_clean.R")

## Data
list_bonica <- c(
  # Republicans
  "cand625nominee", "cand3331", "cand3334nominee", "cand105110", "cand584", "cand144919", 
  "cand992", "cand110286", "cand1403", "cand418", "cand108459", "cand837", 
  "cand100270nominee", "cand1573",
  # Democrats
  "cand221nominee", "cand3333nominee", "cand1572nominee", "cand760", 
  "cand3335nominee", "cand158985", "cand159005", "cand1235", "cand140679",
  "cand1616", "cand744", "cand146299", "cand1600", "cand41775",
  # open
  "cand3335nominee", "cand221nominee", "cand100270nominee", "cand166080", 
  "cand545", "cand132239", "cand31555" ,"cand137524", "cand584", "cand158985", 
  "cand968", "cand41326", "cand1572nominee", "cand1607", "cand3333nominee",
  "cand3334nominee", "cand3331", "cand105110", "cand108459", "cand837", 
  "cand82171","cand625nominee", "cand1235", "cand760", "cand606", "cand1316",
  "cand402", "cand159005", "cand159034", "cand159337", "cand27254", "cand98927", "cand1600", "cand335", "cand68896224", "cand3330", 
  "cand1023", "cand23468", "cand153422","cand1583", "cand151850", "cand130816", 
  "cand75201", "cand141779", "cand1161", "cand110286","cand583nominee", "cand159281", 
  "cand1002", "cand149269", "cand140679", "cand137716", "cand1403", "cand159285",
  "cand141152", "cand50384", "cand144919", "cand1608", "cand61168", "cand142635",
  "cand180820", "cand1603", "cand418", "cand175167", "cand607", "cand909", 
  "cand188224", "cand69030231", "cand50421", "cand47166", "cand1119", "cand5364", "cand147768", 
  "cand190976", "cand142740", "cand197013", "cand43832", "cand140557", "cand100450",
  "cand10nominee", "cand160447", "cand616", "cand143041", "cand1312", "cand145542",
  "cand104638", "cand1635", "cand1588", "cand1592", "cand303", "cand143308", 
  "cand28657", "cand152762", "cand161330", "cand141770", "cand153043", "cand1182", 
  "cand68893433", "cand68896317", "cand189537", "cand137082",
  "cand142904","cand75384", "cand75700", "cand131167", "cand3332nominee")

df_er_open_w2 <-
  df_er_open_w2 |> 
  ungroup() |> 
  # politican_clean_count is missing when the politician belongs to the other
  # party, so none of the scores should count.
  mutate(across(c(recipient.cfscore.dyn, recipient.cfscore.dyn_prop,
                  recipient.cfscore.dyn_moderate, recipient.cfscore.dyn_extreme),
                \(score) if_else(is.na(politican_clean_count), NA, score)),
         recipient.cfscore.dyn_scaled1 = ifelse(party_open_q == "Democrat", recipient.cfscore.dyn, NA),
         recipient.cfscore.dyn_scaled2 = ifelse(party_open_q == "Republican", recipient.cfscore.dyn, NA),
         recipient.cfscore.dyn_scaled_comb = coalesce(abs(recipient.cfscore.dyn_scaled1),recipient.cfscore.dyn_scaled2),
         recipient.cfscore.dyn_scaled_comb = rescale(recipient.cfscore.dyn_scaled_comb),
         recipient.cfscore.dyn_scaled1 = rescale(abs(recipient.cfscore.dyn_scaled1)),
         recipient.cfscore.dyn_scaled2 = rescale(recipient.cfscore.dyn_scaled2),
         recipient.cfscore.dyn_scaled = coalesce(recipient.cfscore.dyn_scaled1,recipient.cfscore.dyn_scaled2),
         recipient.cfscore.dyn_scaled_prop_1 = ifelse(party_open_q == "Democrat", recipient.cfscore.dyn_prop, NA),
         recipient.cfscore.dyn_scaled_prop_2 = ifelse(party_open_q == "Republican", recipient.cfscore.dyn_prop, NA),
         recipient.cfscore.dyn_scaled_moderate_1 = ifelse(party_open_q == "Democrat", recipient.cfscore.dyn_moderate, NA),
         recipient.cfscore.dyn_scaled_moderate_2 = ifelse(party_open_q == "Republican", recipient.cfscore.dyn_moderate, NA),
         recipient.cfscore.dyn_scaled_extreme_1 = ifelse(party_open_q == "Democrat", recipient.cfscore.dyn_extreme, NA),
         recipient.cfscore.dyn_scaled_extreme_2 = ifelse(party_open_q == "Republican", recipient.cfscore.dyn_extreme, NA),
         recipient.cfscore.dyn_scaled_prop_comb = coalesce(abs(recipient.cfscore.dyn_scaled_prop_1), recipient.cfscore.dyn_scaled_prop_2),
         recipient.cfscore.dyn_scaled_prop_comb = rescale(recipient.cfscore.dyn_scaled_prop_comb),
         recipient.cfscore.dyn_scaled_extreme_comb = coalesce(abs(recipient.cfscore.dyn_scaled_extreme_1), recipient.cfscore.dyn_scaled_extreme_2),
         recipient.cfscore.dyn_scaled_extreme_comb = rescale(recipient.cfscore.dyn_scaled_extreme_comb),
         recipient.cfscore.dyn_scaled_moderate_comb = coalesce(abs(recipient.cfscore.dyn_scaled_moderate_1), recipient.cfscore.dyn_scaled_moderate_2),
         recipient.cfscore.dyn_scaled_moderate_comb = rescale(recipient.cfscore.dyn_scaled_moderate_comb),
         # First named = 1, third = 0
         number_inverse = (3 - number) / 2) |>
  dplyr::select(-c(recipient.cfscore.dyn_scaled1, recipient.cfscore.dyn_scaled2)) |>
  ungroup()


df_polinfo <-
  latest_dime_scores(dime, list_bonica) |>
  dplyr::select(cycle, fecyear, bonica.rid, state, seat, cand.gender,
                recipient.cfscore.dyn, dwdime, dwnom1, dwnom2, ICPSR, ICPSR2,
                Cand.ID, FEC.ID, NID, party.orig, party_name)

df_attributes <- read_excel("data/politicians/politicians_attributes.xlsx") |> 
  drop_na(bonica.rid) |> 
  dplyr::select(-c(party, name, executive, state, gender))

df_selected <- 
  df_er_closed |> 
  ungroup() |> 
  dplyr::select(bonica.rid, ResponseId) |> 
  drop_na(bonica.rid) |> 
  mutate(selected = 1)


df_id <- 
  df_er_closed |> 
  ungroup() |> 
  dplyr::select(ResponseId) |> 
  drop_na() |> 
  distinct()

df_long <-
  df_er_closed |> 
  mutate(bonica.rid = ifelse(bonica.rid == "", NA, bonica.rid)) |> 
  dplyr::select(politicians_closed, bonica.rid) |> 
  drop_na() |> 
  distinct() 

df_closed_long_w2 <- 
  crossing(df_long, df_id) |> 
  left_join(df_selected) |> 
  mutate(selected = replace_na(selected, 0)) |> 
  left_join(df_polinfo) |> 
  mutate(executive = ifelse(seat %in% c("state:governor", "federal:president"), 1, 0),
         party_name = replace_na(party_name, "Republican"),
         recipient.cfscore.dyn_scaled1 = ifelse(party_name == "Democrat", recipient.cfscore.dyn, NA),
         recipient.cfscore.dyn_scaled2 = ifelse(party_name == "Republican", recipient.cfscore.dyn, NA),
         recipient.cfscore.dyn_scaled_comb = coalesce(abs(recipient.cfscore.dyn_scaled1),recipient.cfscore.dyn_scaled2),
         recipient.cfscore.dyn_scaled_comb = rescale(recipient.cfscore.dyn_scaled_comb),
         recipient.cfscore.dyn_scaled1 = rescale(abs(recipient.cfscore.dyn_scaled1)),
         recipient.cfscore.dyn_scaled2 = rescale(recipient.cfscore.dyn_scaled2),
         recipient.cfscore.dyn_scaled = coalesce(recipient.cfscore.dyn_scaled1,recipient.cfscore.dyn_scaled2),
         cand.gender = ifelse(politicians_closed == "Greg Abbott", "M",cand.gender ))|> 
  dplyr::select(-c(recipient.cfscore.dyn_scaled1,recipient.cfscore.dyn_scaled2)) |> 
  ungroup() |> 
  left_join(df_attributes) |> 
  left_join(df_er_participants) |> 
  mutate(most_recent_office_f = as.factor(most_recent_office),
         most_recent_office_f = relevel(most_recent_office_f, ref = "president"))

rm(df_long, df_id, df_selected, list_bonica, df_polinfo, df_attributes)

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


## Inline Numbers
## Inline numbers for the manuscript
df_er_open_w2 |> 
  ungroup() |> 
  dplyr::select(politican_clean) |> 
  drop_na(politican_clean) |> 
  add_count(politican_clean) |> 
  distinct() |> 
  mutate(total = sum(n)) |> 
  arrange(-total)

#(592+260+611)/3296
# 611/3296

df_er_open_w2 |> 
  ungroup() |> 
  dplyr::select(politican_clean, party_name) |> 
  filter(party_name %in%  c("Democrat")) |> 
  drop_na(politican_clean) |> 
  add_count(politican_clean) |> 
  distinct() |> 
  mutate(proportion = n/sum(n)) |> 
  arrange(-proportion) |> 
  print(n = 100)

#1 Joseph Biden                 Democrat     592     0.357 
#2 Barack Obama                 Democrat     260     0.157 
#3 Kamala Harris                Democrat     229     0.138 
0.357 + 0.157 + 0.138
# 0.652

df_er_open_w2 |> 
  ungroup() |> 
  dplyr::select(politican_clean, party_name) |> 
  filter(party_name %in%  c("Republican")) |> 
  drop_na(politican_clean) |> 
  add_count(politican_clean) |> 
  distinct() |> 
  mutate(proportion = n/sum(n)) |> 
  arrange(-proportion)|> 
  print(n = 100)

#1 Donald Trump             Republican   611     0.376 
#2 Ron DeSantis             Republican   185     0.114 
#3 Nikki Haley              Republican   104     0.064 
0.376 + 0.114 + 0.064
# 0.554


# Figure 4
figure_1_dem <-
  df_er_open_w2 |> 
  ungroup() |> 
  dplyr::select(politican_clean, party_name) |> 
  filter(party_name %in%  c("Democrat")) |> 
  drop_na(politican_clean) |> 
  add_count(politican_clean) |> 
  distinct() |> 
  mutate(proportion = n/sum(n),
         politican_clean = ifelse(politican_clean == "Hillary Clinton, ambiguous", "Clinton",
                                  ifelse(politican_clean == "John F. Kennedy ambiguous", "Kennedy", 
                                         ifelse(politican_clean == "Alexandria Ocasio Cortez",  "A. Ocasio Cortez", politican_clean))),
         politican_clean = str_remove_all(politican_clean, ", unambiguous")) |> 
  #top_n(15) |> 
  #ggplot(aes(x = reorder(politican_clean, n),fill = party_name)) +
  ggplot(aes(x = reorder(politican_clean, proportion),y = proportion, color = party_name)) +
  #geom_bar(aes(y = stat(count / sum(count)))) +
  geom_point() +
  coord_flip() +
  labs(title = "Democratic Party",
       x = "",
       y = "Proportion",
       #caption = "Question: When you think about the Democratic/Republican Party, which political leader(s) first come to mind? Name up to three ..."
  ) + scale_color_manual(name="Party", 
                         labels = c("Democrat", "Republican"), 
                         values = c("Democrat"="blue", "Republican"="#f8766d")) +
  theme_bw() + 
  theme(legend.position = "none") +
  ylim(0,0.4)

figure_1_rep <-
  df_er_open_w2 |> 
  ungroup() |> 
  dplyr::select(politican_clean, party_name) |> 
  filter(party_name %in%  c("Republican")) |> 
  drop_na(politican_clean) |> 
  add_count(politican_clean) |> 
  distinct() |> 
  mutate(proportion = n/sum(n),
         politican_clean = ifelse(politican_clean == "George W Bush, ambiguous", "Bush", politican_clean),
         politican_clean = str_remove_all(politican_clean, ", unambiguous")) |> 
  #top_n(15) |> 
  #ggplot(aes(x = reorder(politican_clean, n),fill = party_name)) +
  ggplot(aes(x = reorder(politican_clean, proportion),y = proportion, color = party_name)) +
  #geom_bar(aes(y = stat(count / sum(count)))) +
  geom_point() +
  coord_flip() +
  labs(title = "Republican Party",
       x = "",
       y = "Proportion",
       #caption = "Question: When you think about the Democratic/Republican Party, which political leader(s) first come to mind? Name up to three ..."
  ) + scale_color_manual(name="Party", 
                         labels = c("Democrat", "Republican"), 
                         values = c("Democrat"="blue", "Republican"="#f8766d")) +
  theme_bw() + 
  theme(legend.position = "none") +
  ylim(0,0.4)

fig_4_w2 <- figure_1_dem + figure_1_rep + plot_annotation(tag_levels = "A")

## Figure 5
mean(df_er_open_w2$recipient.cfscore.dyn_scaled_prop_comb[df_er_open_w2$party_open_q == 'Democrat'], na.rm = TRUE)
mean(df_er_open_w2$recipient.cfscore.dyn_scaled_prop_comb[df_er_open_w2$party_open_q == 'Republican'], na.rm = TRUE)

ggplot(df_er_open_w2, aes(x = recipient.cfscore.dyn_scaled_prop_comb)) +
  #geom_histogram(aes(x = recipient.cfscore.dyn_scaled_comb, fill = party_open_q, alpha = 0.8)) + 
  geom_histogram(data=subset(df_er_open_w2,party_open_q == 'Democrat'),fill = "blue", alpha = 0.5) +
  geom_histogram(data=subset(df_er_open_w2,party_open_q == 'Republican'),fill = "red", alpha = 0.5) +
  # geom_histogram(aes(x = dwnom2), fill = "blue") + 
  theme_bw()+
  labs(#title = "CF Score Distribution",
    #subtitle = "Political parties are scaled on shared min and max",
    x = "Extremity", y = "Count", fill = "Party")  +
  theme(legend.position = "none") +
  geom_vline(xintercept = 0.80, linetype = "dashed", color = "blue") +
  geom_vline(xintercept = 0.85, linetype = "dashed", color = "red") 
## export as w2_scaled_extremity_distribution 1996x1246

## Table 3
lm_tab3_1 <- feols(recipient.cfscore.dyn_scaled_prop_comb ~ number_inverse, data = df_er_open_w2, se = "cluster", cluster = "ResponseId")
lm_tab3_2 <- feols(recipient.cfscore.dyn_scaled_prop_comb ~ number_inverse*party_open_q, data = df_er_open_w2, se = "cluster", cluster = "ResponseId")

dir.create(here::here("tabs"), recursive = TRUE, showWarnings = FALSE)
etable(
  lm_tab3_1,
  lm_tab3_2,
  tex = TRUE,
  replace = TRUE,
  dict = c(
    recipient.cfscore.dyn_scaled_prop_comb = "Ideological extremity",
    number_inverse = "Recall order (first = 1, third = 0)",
    party_open_qRepublican = "Republican"
  ),
  digits = 3,
  file = here::here("tabs", "table_3.tex")
)
print(etable(lm_tab3_1, lm_tab3_2))

## Figure 6
lm_fig_6 <- feols(recipient.cfscore.dyn_scaled_prop_comb ~ party_open_q * partisan, data = df_er_open_w2, se = "cluster", cluster = "ResponseId")
print(etable(lm_fig_6))

## Table 4
lm_tab4_1 <- lmer(selected ~ recipient.cfscore.dyn_scaled_comb + (1 | ResponseId), data = df_closed_long_w2)
lm_tab4_2 <- lmer(selected ~ recipient.cfscore.dyn_scaled_comb + race_ethnicity + recency + cand.gender + most_recent_office_f + (1 | ResponseId), data = df_closed_long_w2)

save_closed_ended_table(
  list(lm_tab4_1, lm_tab4_2),
  c(
    "(Intercept)" = "Intercept",
    "recipient.cfscore.dyn_scaled_comb" = "Extremity",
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
not_clearly_wrong <- c("Abraham Lincoln", "Theodore Roosevelt", "Thomas Jefferson", "Benjamin Franklin",
                       "Ross Perot", "John F. Kennedy ambiguous")
df_er_open_w2 |>
  filter(!is.na(politican_clean), party_name != party_open_q, !politican_clean %in% not_clearly_wrong) |>
  count(party_open_q, politican_clean, sort = TRUE) |>
  mutate(total = sum(n)) |>
  print()

# Number of three politicians
df_er_open_w2 |> 
  dplyr::select(ResponseId, politicians_open_count) |> 
  distinct() |> 
  add_count(politicians_open_count) 

# Wave 2
476/(93+186+243+476)
#0.4769539

# Wave 1
328/(328+55+9+2)

# Combined
(476+328)/(93+186+243+476+328+55+9+2)


## Gender numbers 
df_gender <- 
  df_er_open_w2 |> 
  dplyr::select(ResponseId, politican_clean, bonica.rid, party_open_q,cand.gender, gender) |> 
  drop_na(politican_clean) |> 
  mutate(cand.gender = ifelse(is.na(cand.gender) & politican_clean %in% c("Janet Mills", "Marianne Williamson", 
                                                                      "Nicole Beus Harris", "Ronna Mcdaniel", 
                                                                      "Sarah Palin"), "F",
                              ifelse(is.na(cand.gender) & !politican_clean %in% c("Janet Mills", "Marianne Williamson", 
                                                                             "Nicole Beus Harris", "Ronna Mcdaniel", 
                                                                             "Sarah Palin"), "M",cand.gender)),
         cand.gender = ifelse(politican_clean == "Maura Healey", "F", cand.gender),
         cand.gender_dummy = ifelse(cand.gender == "F", 1, 0))


table(df_gender$cand.gender)

table(df_gender$cand.gender, df_gender$party_open_q)
2665/(631+2665) 

df_gender |> 
  dplyr::select(cand.gender, party_open_q) |> 
  group_by(party_open_q,cand.gender) |> 
  add_count() |> 
  distinct() |> 
  mutate(Proportion = n /3296,
         cand.gender = ifelse(cand.gender == "F", "Female", "Male"))|> 
  ggplot(aes(x = cand.gender, y = Proportion, fill = party_open_q)) +
  geom_bar(position="dodge", stat="identity") +  
  scale_fill_manual(values = c("blue", "red")) +
  theme_bw() + theme(legend.position = "none") +
  labs(x = "Gender of named politician")


lm_gender <- feols(cand.gender_dummy ~ gender, data = df_gender, se = "cluster", cluster = "ResponseId")
print(etable(lm_gender))



## Race numbers 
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
               "Nikema Williams", "Shontel Brown", "Cory Booker", "Michael Johnson", 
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
                "Alex Padilla", "Ben Ray Lujan", "Catherine Cortez Masto", "Robert Menendez")

asian_moc <- c("Andy Kim", "Jill Tokuda", "Kai Kahele", "Marilyn Strickland", "Michelle Steel", 
               "Shri Thanedar", "Stephanie Bice", "TJ Cox", "Young Kim", "Colleen Hanabusa", 
               "Bobby Scott", "Daniel Akaka", "Steve Austria", "Ami Bera", "Joseph Cao", 
               "Judy Chu", "Hansen Clarke", "Charles Djou", "Tammy Duckworth", "Mervyn Dymally", 
               "John Ensign", "Tulsi Gabbard", "Colleen Hanabusa", "Mazie Hirono", "Mike Honda", 
               "Pramila Jayapal", "Bobby Jindal", "Ro Khanna", "Jay Kim", "Raja Krishnamoorthi", 
               "Ted Lieu", "Bob Matsui", "Doris Matsui", "Spark Matsunaga", "Grace Meng",
               "Norman Mineta", "Patsy Mink", "Patsy Mink", "Stephanie Murphy", "Pat Saiki", 
               "Mark Takai", "Mark Takano", "David Wu", "Vivek Ramaswamy")

df_race <- 
  df_er_open_w2 |> 
  dplyr::select(politican_clean, bonica.rid, party_open_q, race_ethnicity) |> 
  drop_na(politican_clean) |> 
  mutate(race_ethnicity = ifelse(is.na(race_ethnicity) & politican_clean %in% black_moc,"NW",
                                 ifelse(is.na(race_ethnicity) & politican_clean %in% latino_moc,"NW",
                                        ifelse(is.na(race_ethnicity) & politican_clean %in% asian_moc,"NW", race_ethnicity))),
         race_ethnicity = ifelse(is.na(race_ethnicity), "W", race_ethnicity),
         race_ethnicity_dummy = ifelse(race_ethnicity == "NW", 1, 0))

table(df_race$race_ethnicity)

print(table(df_race$race_ethnicity, df_race$party_open_q))

df_race |> 
  ggplot(aes(x = race_ethnicity,  fill = party_open_q)) +
  geom_bar() +  scale_fill_manual(values = c("blue", "red")) +
  theme_bw()


