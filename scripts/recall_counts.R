# Run directly from the project root or source after 00_survey_df_clean.R.
if (sys.nframe() == 0L) source("scripts/00_survey_df_clean.R")

# Table SI 1.1 and Figures SI 1.2-1.4 use one observation per party prompt.
prompt_summary <- study2_counts |>
  summarize(mean = mean(entries), median = median(entries), sd = sd(entries),
            prompts = n(), respondents = n_distinct(ResponseId), .by = question)
print(prompt_summary)

# A respondent can give no entries on one prompt and up to three on the other.
person_counts <- df_er_state_open |>
  summarize(entered = sum(!is.na(entry)),
            retained = sum(!is.na(politicians_state_open)),
            nonfederal = sum(!is.na(entry) & !comment %in% c("drop", "federal")),
            .by = ResponseId)
person_counts |>
  summarize(respondents = n(), blank = sum(entered == 0),
            none_retained = sum(retained == 0),
            none_without_federal = sum(nonfederal == 0)) |>
  print()

plot_prompts <- function(question_label, x_label) {
  answers <- filter(study2_counts, question == question_label)
  ggplot(answers, aes(x = entries)) +
    geom_bar(aes(y = after_stat(count / sum(count))), width = 0.8) +
    scale_x_continuous(breaks = 0:max(answers$entries)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
    theme_bw() +
    theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank()) +
    labs(title = paste0(question_label, " (Study 2)"),
         subtitle = sprintf("%s respondents, two party prompts each",
                            n_distinct(answers$ResponseId)),
         x = x_label, y = "Proportion of party prompts")
}

figures <- list(
  recalled_open_proportion = plot_prompts("Open, all", "Number of politicians recalled"),
  number_recalled_state_proportion = plot_prompts("Open, state and local", "Number of entries retained"),
  number_politicians_closed_proportion = plot_prompts("Closed, all", "Number of politicians selected")
)
for (name in names(figures)) {
  if (sys.nframe() == 0L) {
    ggsave(file.path("figures", paste0(name, ".png")), figures[[name]],
           width = 7.5, height = 5.625, dpi = 200)
  } else if (interactive()) {
    print(figures[[name]])
  }
}
