# Title:   qualtrics.R
# Date:    2023-12-15
# Author:  Daniel Weitzel
# Email:   daniel.weitzel@colostate.edu
# Purpose: Collect data from Qualtrics and prepare it for analysis 

# Working directory and libraries
library(tidyverse)
library(readxl)

source(here::here("R", "dime.R"))

set.seed(20230101L)
dir.create(here::here("data", "build"), recursive = TRUE, showWarnings = FALSE)


scores <- readRDS(here::here("data", "build", "politician_scores.rds")) |>
  filter(study == 2)

df_open_ids_complicated <- read_csv("data/politicians/names_open_to_id.csv", show_col_types = FALSE)

name_corrections <- read_csv("data/politicians/name_corrections.csv", show_col_types = FALSE)

## Load the politicians data 
df_politicians <- read_excel("data/politicians/politicians_attributes.xlsx") |> 
  drop_na(bonica.rid) |> 
  inner_join(dplyr::select(scores, name, politician), by = "name") |>
  dplyr::select(politician, race_ethnicity, recency, most_recent_office)

df_missing_party <- read_csv("data/politicians/partisanship.csv") |> 
  distinct()

# Scores, office and coded attributes by the name each question uses
df_politician_info <- scores |>
  dplyr::select(name, politician, cfscore, seat, cand.gender, party_name = dime_party) |>
  left_join(df_politicians, by = "politician")

cfscores <- deframe(dplyr::select(scores, name, cfscore))
by_name <- transmute(scores, politician = name, cfscore)
clintons <- by_extremity(by_name, c("Bill Clinton", "Hillary Clinton, unambiguous"))
bushes <- by_extremity(by_name, c("George W Bush, unambiguous", "George HW Bush"))

rm(df_politicians)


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
  mutate(party_open_q = ifelse(str_detect(question_open, "5"), "Democrats", "Republicans")) |> 
  group_by(ResponseId, question_stem) |> 
  mutate(number = as.numeric(number),
        politicians_open_lower = str_to_lower(politicians_open)) |> 
  ungroup() |> 
  #unite("party_open", c(party_open, number), sep = "_", remove = FALSE) |> 
  #distinct() |> 
  mutate(politican_clean = ifelse(str_detect(politicians_open_lower,"olta|cara|bennett|gates|kavanaugh|mussolini|acn|sam|cruise|sandler|hire|unila|iris|ami|kiara|none|nike|gucci|bathroom|nikeb|boo|valente|dde|maga|honest|nond|hjjh|fcjj|rizzler|gyat|ohio|fanum|skibidi|gigachad|politic|election|future|mone|luis|ggvyv|yvvygv|vgvuy|yhgvyfgvy|vfv|fuck|orange|them|one|like|king|nice|idk|wisconsin|michigan|manager|sarah|nothing|available|butt|only|caller|first|linnie|nine|good|know|gjsas|sjkhsik|sjoiusi|jgjy|fjfj|forgot|forgo|nobe|nonenone|rudg|nome|mark|hitler|telling|no true|determined|strong|bruce|musk|one|pay|attention|putin|jong|queen|buŕr|white|then|fifth|foreign|rug|tf|rush do|jean pierre|zombies|antonio|fish|naci|bert|cara|naive|puppets|unsure|manipulative|scam|egocentric|democrat|republicans|xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx|xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx|asshole|asshole|nonw|satan|antichrist|epstein|dianne|alex|jim|dave|evelyn|isabella|pololce|vice|remember|conservatives|liberals|moderates|contemporary|taxes|freedoms|first|nonr|mind|gay|ass|homos|trim|guy|dang|anti|derrick|familia|henry|pution|nobody|neutral|not|sure|somebody|crooks|insurrectionists|jail|trustworthy|reliable|dishonest|speaker|jone|non|the|dominican"), "Spam", NA),
         politican_clean = ifelse(str_length(politicians_open_lower) < 3, "Spam", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "biswn|sleepy joe|binden|biddn|bden|joe b|biden|blden|bidon|biedin|baby joe|beiden|baiden|bidden|bidien|boden|buden"), "Joseph Biden", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "oboma|obomba|obama|o'bama|obsma|barack|omaba"), "Barack Obama", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "ocasio cortez|aoc"), "Alexandria Ocasio Cortez", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "abbott|abbot|abot|abott"), "Greg Abbott", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "de saintes|desantis|de santis|destantis|aantis|de santis| de santos|desantes|desania|desantes|desanties|desantus|dessntis|desanttis|desantos|desantis|desantia|desanttis|dessntis|destantis"), "Ron DeSantis", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "camala|camella|harris|haris|hariss|camilla|kalama|kamala|kalmara|kamale|kamila|kamilia|kamillakammala|kammila"), "Kamala Harris", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "lockdown donald|thrump|trump|trumph|trumt|trup|trunp|trumo|teump|trimp"), "Donald Trump", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "clinton"), "Hillary Clinton, ambiguous", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "bill clinton|bill clintin|william clinton|bill clinyon|bill cliton|bill clonton"), "Bill Clinton", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "hillary|hilary|hilory|hilliary"), "Hillary Clinton, unambiguous", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "curz|cruz"), "Ted Cruz", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "bernie|sanders"), "Bernie Sanders", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "mcain|mccain|cain"), "John McCain", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "benjamin harrison"), "Benjamin Harrison", politican_clean), 
         politican_clean = ifelse(str_detect(politicians_open_lower, "jaime harrison"), "Jaime Harrison", politican_clean), 
         politican_clean = ifelse(str_detect(politicians_open_lower, "nicole beus harris"), "Nicole Beus Harris", politican_clean), 
         politican_clean = ifelse(str_detect(politicians_open_lower, "teddy kennedy|ted kennedy"), "ted Kennedy", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "shumer|shummer|schumer"), "Chuck Schumer", politican_clean), 
         politican_clean = ifelse(str_detect(politicians_open_lower, "mitch|maconellj|mcconel|mcconell|mikconll|oconnell|connell"), "Mitch Mcconnell", politican_clean), 
         # A bare "roosevelt" is Franklin for the Democrats and Theodore for the
         # Republicans, as in Study 1
         politican_clean = case_when(
           str_detect(politicians_open_lower, "franklin.*roosevelt") ~ "Franklin D. Roosevelt",
           str_detect(politicians_open_lower, "(teddy|theodore) roosevelt") ~ "Theodore Roosevelt",
           str_detect(politicians_open_lower, "roosevelt") & party_open_q == "Democrats" ~ "Franklin D. Roosevelt",
           str_detect(politicians_open_lower, "roosevelt") ~ "Theodore Roosevelt",
           .default = politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "haley|hayley|haley|niki|halley|haly|haley|nikki|hailey|halley"), "Nikki Haley", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "nancy|palosey|polesi|polosi|poleski|pelo|piloski|poloci|poloski"), "Nancy Pelosi", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "romeny|rommey|romney"), "Mitt Romney", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "nixon|nixion"), "Richard Nixon", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "palin|palen"), "Sarah Palin", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "jim jordan"), "Jim Jordan", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "mark kelly"), "Mark Kelly", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "kevin|mccarthey|mccarthy"), "Kevin McCarthy", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "robert kennedy|robert kenney|robert f kennedy jr"), "Robert F Kennedy ", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "john f robert"), "John F Robert", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "carter"), "Jimmy Carter", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "buttegig|buttigieg|buddigegg"), "Pete Buttigieg", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "booker"), "Cory Booker", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "pres bush|busch|geotge bush|george bush|bush"), "George W Bush, ambiguous", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "bush one|hw bush|bush senior|h w bush|bush sr"), "George HW Bush", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "george w bush|bush jr|bush two|john w bush|boush"), "George W Bush, unambiguous", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "barrasso"), "John Barrasso", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "hassan,"), "Maggie Hassan", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "boebert"), "Lauren Boebert", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "rubio"), "Marco Rubio", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "santas|santos"), "George Santos", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "manchin"), "Joe Manchin", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "marjorie|majorie taylor green|taylor greene|green|mtg"), "Marjorie Taylor Greene", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "pence|pience|pense"), "Mike Pence", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "warren"), "Elizabeth Warren", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "hakeem|jefferies"), "Hakeem Jeffries", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "gore"), "Al Gore", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "emmer|emmere"), "Tom Emmer", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "tim scott"), "Tim Scott", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "tim ryan"), "Tim Ryan", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "tim burton"), "Tim Burton", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "jefferson"), "Thomas Jefferson", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "susan collins"), "Susan Collins", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "ron paul"), "Ron Paul", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "rick scott"), "Rick Scott", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "cheney|chaney"), "Dick Cheney", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "ben carson"), "Ben Carson", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "abraham|abriham|lincoln"), "Abraham Lincoln", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "kinzinger"), "Adam Kinzinger", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "franken"), "Al Franken", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "andrew johnson"), "Andrew Johnson", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "shwarseeneggar|schwarzenegger"), "Arnold Schwarzenegger", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "asa hutcinson"), "Asa Hutchinson", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "barbara lee"), "Barbara Lee", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "ben carson"), "Ben Carson", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "bill lee"), "Bill Lee", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "dole"), "Bob Dole", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "menendez"), "Bob Menendez", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "kemp"), "Brian Kemp", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "newsom|newsome|newsum"), "Gavin Newsom", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "kennedy|kennady"), "John F. Kennedy ambiguous", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "jfk|john  kennedy|john f kennedy|president kennedy|john kenndy|john kennedy"), "John F. Kennedy, unambiguous", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "liz chaney|liz chanie|liz cheney|liz cheney|liz cheney|liz cheyney"), "Liz Cheney", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "graham|lindsey"), "Lindsey Graham", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "fetterman"), "John Fetterman", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "john kasich"), "John Kasich", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "scalise"), "Steve Scalise", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "ronna"), "Ronna Mcdaniel", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "durbin|durban"), "Richard Durbin", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "rudy guiliani"), "Rudy Giuliani", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "tulsi gabbard"), "Tulsi Gabbard", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "benjamin franklin"), "Benjamin Franklin", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "katherine clark"), "Katherine Clark", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "klobashar|klobuchar"), "Amy Klobuchar", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "schemer|schmuer|schummer|scimmer|shumir"), "Chuck Schumer", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "cristie|chirsty|christi|christie|cristy|kristie|christy"), "Chris Christie", politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "raegan|ragan|ragen|raygun|reagan|reagen|regan"), "Ronald Reagan",  politican_clean),
         politican_clean = ifelse(str_detect(politicians_open_lower, "vivik|vivek|vivak|ramaswami|ramishwami|rama swamy|ramaswamy"), "Vivek Ramaswamy", politican_clean)) |> 
  # The patterns above also match parts of other people's names, such as "dole" in
  # "condoleezza"
  left_join(name_corrections, by = "politicians_open_lower") |>
  mutate(politican_clean = coalesce(corrected_name, politican_clean)) |>
  dplyr::select(-corrected_name) |>
  left_join(df_open_ids_complicated) |> 
  mutate(politican_clean = coalesce(politican_clean, politican_clean2)) |> 
  dplyr::select(-ends_with("2")) |> 
  left_join(dplyr::select(df_politician_info, -cfscore), by = c(politican_clean = "name"), relationship = "many-to-one") |> 
  left_join(df_missing_party) |> 
  mutate(party_open_q = ifelse(str_detect(party_open_q,"Demo"), "Democrat",
                               ifelse(str_detect(party_open_q, "Repub"), "Republican", NA)),
         party_name = coalesce(party_name, party_name2), 
         politican_clean_count = ifelse(politican_clean == "Spam", NA, politican_clean),
         politican_clean_count = ifelse(is.na(party_name), NA, politican_clean_count),
         politican_clean_count = ifelse(party_name != party_open_q, NA, politican_clean_count)) |> 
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
         partisan_type = ifelse(is.na(partisan_type), "Independent/Other", partisan_type),
         politican_clean = ifelse(politican_clean == "Spam", NA, politican_clean),
         recency_num = ifelse(recency == "recent", 1, 0),
         recall_white = ifelse(race_ethnicity == "W", 1, 0),
         pres_gov_dummy = ifelse(most_recent_office %in% c("governor", "president"), 1, 0),
         ## proportional coding (ungrouped, seeded, replace = TRUE)
         bush_assign = ifelse(
           politican_clean == "George W Bush, ambiguous",
           sample(c("Senior", "Junior"), size = n(), replace = TRUE, prob = c(0.22, 0.78)),
           NA_character_
         ),
         clinton_assign = ifelse(
           politican_clean == "Hillary Clinton, ambiguous",
           sample(c("Bill", "Hillary"), size = n(), replace = TRUE, prob = c(0.54, 0.46)),
           NA_character_
         ),
         politican_clean_prop = case_when(
           bush_assign == "Junior" ~ "George W Bush, unambiguous",
           bush_assign == "Senior" ~ "George HW Bush",
           clinton_assign == "Bill" ~ "Bill Clinton",
           clinton_assign == "Hillary" ~ "Hillary Clinton, unambiguous",
           .default = politican_clean),
         # Everyone ambiguous counted as the more extreme or more moderate of the two
         politican_clean_extreme = case_when(
           politican_clean == "George W Bush, ambiguous" ~ bushes[2],
           politican_clean == "Hillary Clinton, ambiguous" ~ clintons[2],
           .default = politican_clean),
         politican_clean_moderate = case_when(
           politican_clean == "George W Bush, ambiguous" ~ bushes[1],
           politican_clean == "Hillary Clinton, ambiguous" ~ clintons[1],
           .default = politican_clean)) |> 
  dplyr::select(-c(bush_assign,clinton_assign))
stopifnot(all(na.omit(df_er_open_w2$politican_clean) %in% scores$name))
rm(df_open_ids_complicated)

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
  mutate(issue_coded = ifelse(str_detect(issues_open, "woman|Woman|women|Women"), "Women", NA_character_),
         issue_coded = ifelse(str_detect(issues_open, "AntiChoice|Pro choice|Prochoice|Pro life|Pro Choice|abortion|Abortion|Abotion|Aboriton|Roe vs wade|Pro Life|Reproductive|Repo"), "Abortion", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "Disability|Accessibility|Inclusiveness|CRT|Inclusive|minorites|Homophobia|color|civil|right|Civil Right|LGBT|equity|Gender|gender|Lgbtq|Black|black|Social Justice|Equity|Diversity|diversity|inclusivity|Racism|racism|Woke|woke|Equal|equal|LGBTQ|BLM|Poc|Migrants|race|Race|racial|Racial|Same sex|same sex|Gay|gay|trans|Trans|Black lives matter"), "Minority Rights", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "Gum|gun|Gun|Second|second|firearm|firearms"), "2nd Ammendment", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "Drill|Fuel|Solar|Green|Nature|sustainability|CLimate|climate|Climate|environ|Environ|warming|Warming"), "Climate/Environment", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "Trump|trump|TRUMP"), "Trump (pro/anti)", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "Biden|biden|BIDEN|Byden"), "Biden (pro/anti)", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "Education|education"), "Education", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "Christ|Conservative|values|Liberal|Values|conservative|progressive|Patriot|liberal|Traditional|Moral|moral|Relig|relig"), "Trad. Values", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "Energy|energy|Oil|oil|Gas|gas"), "Energy", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "Jail|Safety|Court|Violence|Law|law|Order|order|home land security|Police|police|drug|Drug|crime|Crime|justice|Justice|Public safety"), "Police/Crime", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "Coronavirus|programs|Hand|Homelessness|Housing|Public|senior|Services|Social|class|Vaccines|Covid|healtcare|Heath|low income|Poverty|poverty|homeless|healthcare|underprivileged|Social security|Social Security|social security|welfare|Welfare|Medi|medi|Health|health"), "Welfare/Healthcare", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "funding|Spend|reform|Budject|Income|income|Ecomony|econ|gas|Gas|Econ|budge|Loans|loans|Recession|Transport|Treasury|trade|Trade|Prices|prices|Bills|Economy|economy|Deficit|Class|jobs|Jobs|Spending|spending|Cost|cost|budget|Budget|Wages|wages|Unemployment|unemployment|Inflation|inflation|Tax|tax|Retirement|Debt|debt|unions|Exonomics|Corporate|Employment|Job|Closing|funding|Vacations|forgiveness|Infrastructure|Price|involvement|Corporate|richer|TAXES|Union|money|Money|restraint|buisness|Privatization|ECONOMY|shutdown"), "Economy/Finances", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "IMIGRATION|Immagration|Immerigation|illegals|Imigration|Illegals|Mexico|Immigr|Boader|boader|Immigration|immigration|immigrants|imirgation|Imagation|Visa|visa|Border|border|Boarder|boarder"), "Immigration/Border", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "Impeach|impeach|Disinformation|nominee|white house|White House|White house|Gerry|gerry|allegations|Democracy|democracy|immunity|Voting|voting|Voter|voter|Election|election|interference|Interference|Insurrection|insurrection|Maga|Cover up|Totalitarianism|dictatorship|fascist|No clear|messaging|coordination|January|Fascism|Term|Disagreements|Extremism|haley|Misinformation|Obstruction|DEMOCRACY|primary|primary|candidate|swamp|Lago|polls|senate|president|Bush|Clinton|Hilary|Hillary|Obama"), "Election/Democracy", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "Defense|security|Isolationism|Security|countries|UKAICRAIN|oversea|Protection|global|Afghanistan|World|Russia|peace|Peace|isreal|Ukrainian|National security|national security|National Security|china|China|Isarel|Israel|israel|WAR|veterans|Us safty|Ukraine|Military|military|Conflict|conflcit|war|War|Crisis|crisis|Terror|terror|Weapon|weapon|Foreign|foreign "), "Foreign Policy/Conflicts/Military", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "Accountability|vigilantes|first|Arrogance|intrest|autocratic|Bigotry|Billionaires|Middle|Bullied|Censorship|Cheating|compromise|Control|Corruption|chaos|Dividing|Elitist|state|Evil|Fighting|peers|pockets|For the ple|sexual|everything|Getting along|Getting things done|goverment over people|freedoms|Greed|Helping|Hipicrats|Homophobic|Honest|honest|cry|Infighting|machine|down|rude|Liar|Liberty|Lies|fear|resolved|losers|Make money|moderation|lies|extremists|Nonextremis|intrest|caring|Obstructionism|Okay|minded|stupid|outspoken|Patriots|Personal|greed|Power|power|Prejudice|Pushing an agenda|respect|richer|Rights|Save the US|Scamming|Sensitive|Sex|solid|Solid|bulling|opposite|Stormy|Subliminal|Suppression|American people|allengation|appreciate|hate|work more with|soft|Weak|together|Worried|Dumb|dumb|Irrational|Hate|rights for criminals|partisan|Partisan|grift|Entitlement|hearts|disbanded|overhaul|blood|traitors|protecting criminals|Propaganda|Theifs|Themselves|Selfish|Rewrite|Unamerican|Trustworthiness|treason|Treason|corruption|bankruptcy|leadership|Thieved|Too arrogant|lying|integrity|hte republicans|folk|cheat on their wives|devil|Not for Americans|Cover ups|Criminals|Lying|Unconstitutional|meanness"), "Valence", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "Big  government|corporations|deregulation|Government control|limited government|Cannabis|Change|Freedom|Government|Left wing|Leisure|Liberal|Marijuana|Marijuana|Policies|Domestic|speech|Help|Meat|People|leaks"), "Other", issue_coded),
         issue_coded = ifelse(str_detect(issues_open, "None|Nothing|Slaves|Beer and money|none|image|nonr|I don\'t know|Unsure|Allies|Not sure|No central platform|Idk|I don\'t|Pay attention|Not a clue at|All|No more thoughts|none come to mind|Had|John|I need government assistance|The government|I do not really think about it|Same as above|Same|Don\'t|The lack of votes we are getting as Wilkes clone|American built on|That about sums it up for me|Don\'t know"), "No issue", issue_coded)) |> 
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
   df_politician_info, by_name, df_missing_party)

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

