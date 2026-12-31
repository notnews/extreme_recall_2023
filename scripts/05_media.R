# 05_media.R
# Relate how often politicians are recalled in Study 1 to their time on cable news.
# Writes figs/media_recall_w1.pdf (Figure 8), tabs/table_5.tex, and the appendix
# tables tabs/table_si_media_no_obama.tex and tabs/table_si_media_observed.tex.
# Reads data/build/study1_clean.rds from script 01.

library(tidyverse)
library(fixest)
library(ggrepel)

# 1. Mentions and screen time for each politician ---

# The Stanford Cable TV News Analyzer covers people with at least 10 hours on
# screen between January 2010 and August 2020. Someone below that cutoff averaged
# under an hour a year, so we give them one hour in 2013.
minutes_if_below_cutoff <- 60

# On Stanford's list, so above the cutoff, but missing from the Kim et al. panel
not_in_panel <- c("Sarah Palin", "Jon Huntsman", "Karl Rove")

# Every other office was held by five or fewer of the politicians named
main_offices <- c("president", "vice president", "secretary of state", "governor", "senator", "representative")

load(here::here("data", "kim_et_al", "dataverse_files", "screen_panel.RData"))
screen_time <- screen.all |>
  filter(year == 2013) |>
  summarize(minutes = sum(screentime) / 60, .by = stanford_name)
stopifnot(!any(str_to_lower(not_in_panel) %in% screen.all$stanford_name))

facts <- readRDS(here::here("data", "build", "politicians.rds")) |>
  filter(study == 1) |>
  # The panel writes names in lower case without punctuation
  mutate(tv_name = str_remove_all(str_to_lower(politician), "[.']"))

politicians <- readRDS(here::here("data", "build", "study1_clean.rds")) |>
  filter(!is.na(name_prop)) |>
  summarize(mentions = n(), extremity = first(extremity), .by = c(name_prop, party_name)) |>
  left_join(facts, by = c(name_prop = "name"), relationship = "one-to-one") |>
  left_join(screen_time, by = c(tv_name = "stanford_name"), relationship = "one-to-one") |>
  filter(!politician %in% not_in_panel) |>
  mutate(
    log_mentions = log(mentions),
    has_screen_time = !is.na(minutes),
    log_minutes = log(coalesce(minutes, minutes_if_below_cutoff)),
    office = fct_other(office, keep = main_offices) |> fct_relevel("president"),
    politician_race = fct_relevel(politician_race, "white"),
    politician_gender = fct_relevel(politician_gender, "male")
  )

observed <- filter(politicians, has_screen_time)
print(count(politicians, has_screen_time))
print(filter(politicians, politician == "George W. Bush")$minutes / 60)
for (variable in c("party_name", "politician_gender", "politician_race", "recent", "office")) {
  print(count(politicians, .data[[variable]]))
}

# 2. Figure 8 ---

fig_media <- observed |>
  ggplot(aes(log_minutes, log_mentions)) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "grey70") +
  geom_point(size = 1) +
  geom_text_repel(aes(label = politician), size = 2.8, seed = 1, max.overlaps = 15) +
  labs(x = "Screen time in 2013 (minutes, logged)", y = "Mentions in Study 1 (logged)") +
  theme_bw()
ggsave(here::here("figs", "media_recall_w1.pdf"), fig_media, width = 9.5, height = 5.5)

# 3. Tables ---

fit_models <- function(data) {
  controls <- "politician_gender + politician_race + party_name + recent + office"
  list(
    feols(log_mentions ~ log_minutes, data = data),
    feols(as.formula(paste("log_mentions ~ log_minutes +", controls)), data = data),
    feols(as.formula(paste("log_mentions ~ log_minutes + extremity +", controls)), data = data)
  )
}

labels <- c(
  log_mentions = "Mentions (logged)",
  log_minutes = "Screen time in 2013 (logged)",
  extremity = "Ideological extremity",
  politician_genderfemale = "Gender: Female",
  "politician_racenon-white" = "Race: Non-White",
  party_nameRepublican = "Party: Republican",
  recentyes = "Contemporaneous",
  officegovernor = "Governor",
  officeOther = "Other office",
  officerepresentative = "House",
  "officesecretary of state" = "Secretary of state",
  officesenator = "Senate",
  "officevice president" = "Vice president"
)

save_media_table <- function(models, file, headers = NULL) {
  etable(
    models,
    tex = TRUE,
    replace = TRUE,
    dict = labels,
    digits = 2,
    digits.stats = 2,
    fitstat = ~ n + r2,
    signif.code = c("***" = 0.001, "**" = 0.01, "*" = 0.05),
    headers = headers,
    file = here::here("tabs", file)
  )
  print(etable(models, digits = 2))
}

no_obama <- \(data) filter(data, politician != "Barack Obama")

save_media_table(fit_models(politicians), "table_5.tex")
save_media_table(fit_models(no_obama(politicians)), "table_si_media_no_obama.tex")
save_media_table(
  c(fit_models(observed), fit_models(no_obama(observed))),
  "table_si_media_observed.tex",
  headers = list(Sample = list("With Obama" = 3, "Without Obama" = 3))
)

# The screen-time coefficient under the literal cutoff of 10 hours
at_cutoff <- mutate(politicians, log_minutes = log(coalesce(minutes, 600)))
print(etable(fit_models(at_cutoff), keep = "log_minutes"))
