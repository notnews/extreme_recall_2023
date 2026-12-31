# DIME scores for politicians, from the 1979-2020 recipient file.
#
# A politician's score is their most recent dynamic CFscore from a race they ran
# in. Bonica (2014, "Mapping the Ideological Marketplace") estimates a score for
# an election cycle only when the candidate raised money from at least 25
# distinct donors in it. DIME also reports scores for cycles below that line:
# Barack Obama's 2016 score rests on one donor. It also files a politician's PAC
# under the politician's ID, so candidate records are kept and PACs are dropped.

MIN_DONORS <- 25

read_dime <- function() {
  readr::read_csv(
    here::here("data", "cf_scores", "dime_recipients_1979_2020.csv.gz"),
    show_col_types = FALSE
  ) |>
    dplyr::mutate(party_name = dplyr::case_when(
      party.orig == "100" ~ "Democrat",
      party.orig == "200" ~ "Republican"
    ))
}

# One row per politician. Someone who never reached 25 donors in a cycle keeps
# their latest race, with the dynamic score missing.
latest_dime_scores <- function(dime, ids, through = 2020) {
  dime |>
    dplyr::filter(bonica.rid %in% ids, recipient.type == "cand", cycle <= through) |>
    dplyr::mutate(
      scored = !is.na(recipient.cfscore.dyn) & dplyr::coalesce(num.givers, 0) >= MIN_DONORS,
      recipient.cfscore.dyn = dplyr::if_else(scored, recipient.cfscore.dyn, NA)
    ) |>
    # Sanders and Gabbard also have a congressional record for 2020, when they
    # ran for president
    dplyr::arrange(dplyr::desc(scored), dplyr::desc(cycle), seat != "federal:president") |>
    dplyr::distinct(bonica.rid, .keep_all = TRUE) |>
    dplyr::mutate(executive = stringr::str_detect(seat, "president|governor")) |>
    dplyr::select(-scored)
}
