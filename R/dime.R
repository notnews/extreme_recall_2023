# DIME scores for politicians, from the 1979-2020 recipient file.
#
# A politician's score is their most recent dynamic CFscore as a candidate. Bonica (2014, "Mapping the Ideological Marketplace") estimates a score for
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

# One row per ID. DIME gives a presidential nominee a second ID for that campaign
# ("cand625nominee" is John McCain in 2008). The two are scored separately, so
# the ID lists decide which one stands for the politician.
latest_dime_scores <- function(dime, ids, through = 2020, min_donors = MIN_DONORS) {
  dime |>
    dplyr::filter(bonica.rid %in% ids, recipient.type == "cand", cycle <= through) |>
    dplyr::mutate(
      scored = !is.na(recipient.cfscore.dyn) & dplyr::coalesce(num.givers, 0) >= min_donors,
      recipient.cfscore.dyn = dplyr::if_else(scored, recipient.cfscore.dyn, NA),
      executive = stringr::str_detect(seat, "president|governor")
    ) |>
    # Sanders and Gabbard also have a congressional record for 2020, when they
    # ran for president. Others with two races in a cycle, such as a state
    # legislator elected to Congress, take the one with more donors.
    dplyr::arrange(
      dplyr::desc(scored), dplyr::desc(cycle), seat != "federal:president", dplyr::desc(num.givers)
    ) |>
    dplyr::distinct(bonica.rid, .keep_all = TRUE) |>
    dplyr::select(-scored)
}
