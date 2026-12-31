# From what a respondent wrote to the politician they meant.

# Which politician each distinct answer refers to, for one study. `name` is missing
# for non-answers. An answer gets a row for each party asked about, since a bare
# "Roosevelt" is Franklin for the Democrats and Theodore for the Republicans.
read_answers <- function(study) {
  readr::read_csv(here::here("data", "politicians", "answers.csv"), show_col_types = FALSE) |>
    dplyr::filter(.data$study == .env$study) |>
    dplyr::mutate(party_asked = dplyr::coalesce(party_asked, "Democrat;Republican")) |>
    tidyr::separate_longer_delim(party_asked, ";") |>
    dplyr::select(answer, party_asked, name)
}

# "Bush" and "Clinton" each fit two politicians. Return three versions of every
# name. `prop` draws one of the two at random, in proportion to how often each is
# named clearly. `moderate` and `extreme` give every such answer to the same one.
# `pairs` has the ambiguous names, each with its two politicians, moderate first.
allocate_ambiguous <- function(names, pairs) {
  allocated <- tibble::tibble(prop = names, moderate = names, extreme = names)
  for (ambiguous in names(pairs)) {
    pair <- pairs[[ambiguous]]
    clear <- purrr::map_int(pair, \(politician) sum(names == politician, na.rm = TRUE))
    message(ambiguous, ": ", paste(pair, scales::percent(clear / sum(clear), 0.1), collapse = ", "))
    drawn <- sample(pair, length(names), replace = TRUE, prob = clear)
    rows <- names %in% ambiguous
    allocated$prop[rows] <- drawn[rows]
    allocated$moderate[rows] <- pair[1]
    allocated$extreme[rows] <- pair[2]
  }
  allocated
}
