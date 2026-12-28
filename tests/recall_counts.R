# Run from the repository root with Rscript --vanilla tests/recall_counts.R
source("scripts/00_survey_df_clean.R")
stopifnot(nrow(df_er_clean) == 733, !anyDuplicated(df_er_clean$ResponseId),
          nrow(df_er_state_open) == 362 * 6,
          all(df_er_state_open$experiment == "state"),
          all(df_er_state_open$party == ifelse(startsWith(df_er_state_open$question_open, "Q11."), "rep", "dem")),
          nrow(df_er_issues_open) == 371 * 6,
          all(df_er_issues_open$experiment == "issue"),
          all(df_er_issues_open$party == ifelse(startsWith(df_er_issues_open$question_open, "Q9."), "rep", "dem")),
          all(df_er_closed$party == ifelse(startsWith(df_er_closed$question_closed, "Q5."), "dem", "rep")))
source("scripts/recall_counts.R")
stopifnot(nrow(person_counts) == 362,
          sum(person_counts$entered == 0) == 14,
          sum(person_counts$retained == 0) == 50,
          sum(person_counts$nonfederal == 0) == 68,
          sum(df_er_state_open$comment == "drop", na.rm = TRUE) == 246,
          sum(df_er_state_open$comment == "federal", na.rm = TRUE) == 134,
          nrow(study2_mentions) == 3195,
          sum(study2_mentions$politican_clean %in%
              c("Joseph Biden", "Barack Obama", "Donald Trump")) == 1431)

expected <- list(
  c(133, 253, 298, 782),
  c(186, 222, 112, 204),
  c(8, 80, 90, 113, 110, 111, 130, 123, 139, 131, 109, 96, 62, 68, 43, 53)
)
for (i in seq_along(expected)) {
  counts <- expected[[i]]
  plot <- figures[[i]]
  bars <- ggplot_build(plot)$data[[1]]
  stopifnot(nrow(plot$data) == sum(counts),
            all(bars$x == seq_along(counts) - 1),
            max(abs(bars$y - counts / sum(counts))) < 1e-10)
}

invalid_order <- try(check_block(TRUE, 1, 1, data.frame(answer = NA)), silent = TRUE)
unasked_entry <- try(check_block(FALSE, NA, NA, data.frame(answer = "x")), silent = TRUE)
stopifnot(inherits(invalid_order, "try-error"), inherits(unasked_entry, "try-error"))
