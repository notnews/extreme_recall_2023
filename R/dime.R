# Pick each politician's DIME score. Only scripts/00_politician_scores.R uses this;
# the analyses read the files it writes.
#
# DIME has a row for every election cycle in which a politician's campaign got
# money. We want the score closest to the survey that reflects a real campaign:
#   1. Pool every candidate record that belongs to the politician. DIME gives
#      presidential nominees a second ID ("cand625nominee" is John McCain in 2008)
#      and sometimes splits people who change office. PACs are left out.
#   2. Drop cycles after the politician's last race before the survey. Old campaigns keep getting
#      stray money: George W. Bush has a 2010 score from two donors.
#   3. Drop cycles with fewer than 25 donors, the minimum in Bonica (2014,
#      "Mapping the Ideological Marketplace").
#   4. Take the latest cycle left. If there are two races in it, take the one with
#      more donors.

MIN_DONORS <- 25

read_dime <- function() {
  readr::read_csv(
    here::here("data", "cf_scores", "dime_recipients_1979_2020.csv.gz"),
    show_col_types = FALSE
  ) |>
    dplyr::filter(recipient.type == "cand") |>
    dplyr::mutate(
      bonica.rid = stringr::str_remove(bonica.rid, "nominee$"),
      party_name = dplyr::case_when(
        party.orig == "100" ~ "Democrat",
        party.orig == "200" ~ "Republican"
      )
    )
}

# `ids` has a row for each politician and DIME ID. `through` is the last cycle to
# use. Returns one row per politician; the score is missing if no cycle qualifies.
score_politicians <- function(dime, ids, through) {
  dime |>
    dplyr::inner_join(ids, by = "bonica.rid", relationship = "many-to-one") |>
    dplyr::filter(cycle <= through) |>
    # `fecyear` is the election a row's money was raised for
    dplyr::mutate(last_race = max(fecyear), .by = politician) |>
    dplyr::mutate(
      usable = !is.na(recipient.cfscore.dyn) & cycle <= last_race & dplyr::coalesce(num.givers, 0) >= MIN_DONORS,
      cfscore = dplyr::if_else(usable, recipient.cfscore.dyn, NA)
    ) |>
    # Bernie Sanders's Senate and presidential rows for 2020 report the same donors
    dplyr::arrange(
      dplyr::desc(usable), dplyr::desc(cycle), dplyr::desc(num.givers), seat != "federal:president"
    ) |>
    # Some rows leave out party or gender, so take them from the next one that has them
    tidyr::fill(party_name, cand.gender, .direction = "up", .by = politician) |>
    dplyr::distinct(politician, .keep_all = TRUE) |>
    dplyr::select(politician, cfscore, bonica.rid, cycle, donors = num.givers, seat, cand.gender, dime_party = party_name)
}

# Higher = further from the other party
extremity <- function(cfscore, party) dplyr::if_else(party == "Democrat", -cfscore, cfscore)

# Extremity from 0 (most moderate politician recalled) to 1 (most extreme)
scale_extremity <- function(cfscore, party) scales::rescale(extremity(cfscore, party))

# Two politicians who share a last name, the more moderate one first
by_extremity <- function(scores, politicians) {
  found <- scores[match(politicians, scores$politician), ]
  stopifnot(!anyNA(found$cfscore))
  found$politician[order(abs(found$cfscore))]
}
