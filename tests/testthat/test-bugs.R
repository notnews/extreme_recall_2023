# Regression tests for bug fixes in 00_survey_df_clean.R, 01_results_w1.R,
# 02_results_w2.R, and 03_si.R.

w1 <- readRDS(here::here("data", "build", "study1_clean.rds"))
s2 <- readRDS(here::here("data", "build", "study2_analysis.rds"))

test_that("Study 1 Clinton and Bush ambiguous codings are preserved and ordered", {
  clinton_ambig <- dplyr::filter(w1, !is.na(name), politician_as_entered %in% c("clinton", "klinton", "clintony"))
  expect_gt(nrow(clinton_ambig), 0L)
  expect_true(all(clinton_ambig$name_extreme == "hillary clinton"))
  expect_true(all(clinton_ambig$name_moderate == "bill clinton"))
  expect_true(all(clinton_ambig$name_prop %in% c("bill clinton", "hillary clinton")))

  bush_ambig <- dplyr::filter(w1, !is.na(name), politician_as_entered %in% c("president bush", "george bush", "bush"))
  expect_gt(nrow(bush_ambig), 0L)
  expect_true(all(bush_ambig$name_extreme == "george h. w. bush"))
  expect_true(all(bush_ambig$name_moderate == "george w bush"))
  expect_true(all(bush_ambig$name_prop %in% c("george w bush", "george h. w. bush")))
})

test_that("Study 1 leaves politicians named for the wrong party unscored", {
  excluded <- dplyr::filter(w1, is.na(name))
  expect_true(all(c("bill clinton", "hillary", "bush") %in% excluded$politician_as_entered))
  scored <- c("name_prop", "name_moderate", "name_extreme", "recipient.cfscore.dyn_scaled_prop_comb")
  expect_contains(names(excluded), scored)
  expect_true(all(is.na(excluded[scored])))
})

test_that("moderate <= prop <= extreme means hold in both studies and parties", {
  for (p in c("Democrat", "Republican")) {
    sub1 <- dplyr::filter(w1, party_name == p)
    m_mod1 <- mean(sub1$recipient.cfscore.dyn_scaled_moderate_comb, na.rm = TRUE)
    m_prop1 <- mean(sub1$recipient.cfscore.dyn_scaled_prop_comb, na.rm = TRUE)
    m_ext1 <- mean(sub1$recipient.cfscore.dyn_scaled_extreme_comb, na.rm = TRUE)
    expect_lt(m_mod1, m_prop1)
    expect_lt(m_prop1, m_ext1)

    sub2 <- dplyr::filter(s2$df_er_open_w2, party_open_q == p)
    m_mod2 <- mean(sub2$recipient.cfscore.dyn_scaled_moderate_comb, na.rm = TRUE)
    m_prop2 <- mean(sub2$recipient.cfscore.dyn_scaled_prop_comb, na.rm = TRUE)
    m_ext2 <- mean(sub2$recipient.cfscore.dyn_scaled_extreme_comb, na.rm = TRUE)
    expect_lte(m_mod2, m_prop2)
    expect_lte(m_prop2, m_ext2)
  }
})

test_that("Study 2 issue and state-politician party labels match Qualtrics blocks", {
  issues <- s2$df_er_issues_open
  expect_true(all(issues$party[stringr::str_starts(issues$question_open, "Q9")] == "rep"))
  expect_true(all(issues$party[stringr::str_starts(issues$question_open, "Q10")] == "dem"))
  expect_setequal(unique(issues$party), c("dem", "rep"))

  state <- s2$df_er_state_open
  expect_true(all(state$party[stringr::str_starts(state$question_open, "Q11")] == "rep"))
  expect_true(all(state$party[stringr::str_starts(state$question_open, "Q12")] == "dem"))
  expect_setequal(unique(state$party), c("dem", "rep"))
})

test_that("State questions count only the respondents who were asked", {
  state <- s2$df_er_state_open
  expect_equal(dplyr::n_distinct(state$ResponseId), 362)
  expect_equal(dplyr::n_distinct(s2$df_er_issues_open$ResponseId), 371)
  expect_length(intersect(state$ResponseId, s2$df_er_issues_open$ResponseId), 0)
})

test_that("Junk and out-of-state answers earn no credit for state recall", {
  answers <- dplyr::filter(s2$df_er_state_open, !is.na(entry))
  expect_setequal(
    unique(answers$office),
    c("state_local", "congress", "other_state", "national", "unidentified", "non_answer")
  )
  junk <- dplyr::filter(answers, entry %in% c("none", "idk", "peter griffin", "baphomet", "donald trump"))
  expect_gt(nrow(junk), 0L)
  expect_false(any(junk$office %in% c("state_local", "congress")))

  # Every answer from this respondent is about Indiana, but they live in Maryland.
  mover <- answers$ResponseId[answers$entry == "suzanne crouch" & answers$state == "MD"]
  counts <- s2$df_er_state_open$politicians_state_open_count
  expect_true(all(counts[s2$df_er_state_open$ResponseId %in% mover] == 0))
  expect_equal(as.vector(table(counts) / 3), c(354, 227, 88, 55))

  named <- dplyr::summarize(
    s2$df_er_state_open,
    state_local = any(office %in% "state_local"),
    with_congress = any(office %in% c("state_local", "congress")),
    .by = ResponseId
  )
  expect_equal(sum(!named$state_local), 108)
  expect_equal(sum(!named$with_congress), 88)
})

test_that("Closed-ended choices carry the party of their question", {
  closed <- s2$df_er_closed
  expect_true(all(closed$party[stringr::str_starts(closed$question_closed, "Q5")] == "dem"))
  expect_true(all(closed$party[stringr::str_starts(closed$question_closed, "Q6")] == "rep"))
})

test_that("Recall order runs from 1 for the first name to 0 for the third", {
  expect_equal(w1$number_inverse, c(1, 0.5, 0)[w1$recall_order])
  expect_equal(s2$df_er_open_w2$number_inverse, c(1, 0.5, 0)[s2$df_er_open_w2$number])
})

test_that("Study 2 leaves politicians named for the wrong party unscored", {
  open <- s2$df_er_open_w2
  scored <- c("recipient.cfscore.dyn_scaled_prop_comb", "recipient.cfscore.dyn_scaled_moderate_comb",
              "recipient.cfscore.dyn_scaled_extreme_comb")
  expect_contains(names(open), scored)
  wrong <- dplyr::filter(open, !is.na(politican_clean), party_name != party_open_q)
  expect_true(all(c("Joseph Biden", "Donald Trump") %in% wrong$politican_clean))
  expect_true(all(is.na(wrong[scored])))
  expect_false(any(c("chuck hagel", "orin hatch") %in% w1$name))
})

test_that("Healey, Youngkin and Hutchinson are not linked to other candidates", {
  open <- s2$df_er_open_w2
  expect_false(any(c("cand69014415", "cand190769") %in% open$bonica.rid))
  expect_equal(unique(open$bonica.rid[open$politican_clean %in% "Maura Healey"]), "cand175167")
  expect_equal(unique(open$bonica.rid[open$politican_clean %in% "Asa Hutchinson"]), "cand5364")
})

test_that("Study 2 scores come from cycles with at least 25 donors, not PACs", {
  source(here::here("R", "dime.R"), local = TRUE)
  score <- function(donors, cfscore, type = "cand", cycle = 2010) {
    tibble::tibble(bonica.rid = "x", cycle = cycle, seat = "state:governor", recipient.type = type,
                   num.givers = donors, recipient.cfscore.dyn = cfscore)
  }
  latest <- function(...) latest_dime_scores(dplyr::bind_rows(...), "x")$recipient.cfscore.dyn
  expect_equal(latest(score(900, 1.2), score(1, 0.3, cycle = 2014)), 1.2)
  expect_equal(latest(score(900, 1.2), score(900, 1.8, type = "comm", cycle = 2014)), 1.2)
  expect_equal(latest(score(24, 1.2)), NA_real_)
  expect_equal(latest(score(30, 0.2), score(900, 1.2)), 1.2)

  open <- dplyr::distinct(s2$df_er_open_w2, politican_clean, recipient.cfscore.dyn)
  scores <- tibble::deframe(tidyr::drop_na(open))
  expect_equal(unname(scores["Barack Obama"]), -1.384)
  expect_equal(unname(scores["Sarah Palin"]), 1.191)
  expect_equal(unname(scores["Eric Schmitt"]), 1.062)
  expect_equal(unname(scores["Gavin Newsom"]), -0.568)
  expect_equal(max(abs(scores)), unname(scores["Donald Trump"]))
})

test_that("Marianne Williamson counts and is scored as a Democrat", {
  named <- dplyr::filter(s2$df_er_open_w2, politican_clean == "Marianne Williamson")
  expect_equal(nrow(named), 3L)
  expect_equal(unique(named$party_name), "Democrat")
  expect_equal(named$politican_clean_count, named$politican_clean)
  expect_equal(unique(named$recipient.cfscore.dyn), -1.164)
})

test_that("Study 1 closed-ended politicians carry their own extremity scores", {
  closed <- readr::read_csv(here::here("data", "turk", "politicians_closed_ended.csv"), show_col_types = FALSE) |>
    dplyr::transmute(name = tolower(name_of_politician), extremity) |>
    tidyr::drop_na()
  open <- w1 |>
    dplyr::ungroup() |>
    dplyr::distinct(name = name_prop, open_extremity = recipient.cfscore.dyn_scaled_prop_comb) |>
    dplyr::distinct(name, .keep_all = TRUE)
  closed <- dplyr::left_join(dplyr::mutate(closed, name = gsub(".", "", name, fixed = TRUE)), open, by = "name")
  expect_false(anyNA(closed$open_extremity))
  expect_equal(closed$extremity, closed$open_extremity, tolerance = 0.005)
})

test_that("Tables 2 and 4 are written from the models", {
  for (table in c("table_2.tex", "table_4.tex")) {
    lines <- readLines(here::here("tabs", table))
    expect_true(any(grepl("^Extremity & ", lines)))
    expect_true(any(grepl("^Contemporaneous & ", lines)))
  }
  # The published Table 2 has 23 politicians for each of 345 respondents
  expect_true(any(grepl("^Observations & 8625 & 8625 & ", readLines(here::here("tabs", "table_2.tex")))))
  # All 28 listed politicians with a DIME score, for each of 733 respondents
  expect_equal(sum(!is.na(s2$df_closed_long_w2$recipient.cfscore.dyn_scaled_comb)), 28 * 733)
})

test_that("Every scored Study 1 politician has a DIME ID for the Congress comparison", {
  ids <- readr::read_csv(here::here("data", "politicians", "w1_dime_ids.csv"), show_col_types = FALSE)
  expect_false(anyDuplicated(ids$name) > 0)
  scored <- dplyr::filter(w1, !is.na(recipient.cfscore.dyn_scaled_prop_comb))
  expect_in(stringr::str_squish(scored$name_prop), ids$name)
})

test_that("Recalled politicians are compared with Congress on one scale", {
  rows <- grep("^Study", readLines(here::here("tabs", "table_si_congress.tex")), value = TRUE)
  cells <- do.call(rbind, strsplit(sub("\\\\\\\\$", "", rows[-1]), " & "))
  means <- tapply(as.numeric(cells[, 5]), list(paste(cells[, 1], cells[, 2]), cells[, 3]), identity)
  expect_equal(dim(means), c(4L, 2L))
  expect_true(all(means[, "Recalled politicians (mentions)"] > means[, "Members of Congress"]))
})

test_that("Roosevelts are told apart by first name, or by the party asked about", {
  w2 <- readRDS(here::here("data", "build", "study2_analysis.rds"))$df_er_open_w2
  roosevelt <- dplyr::filter(w2, grepl("roosevelt", politicians_open_lower))
  franklin <- grepl("franklin", roosevelt$politicians_open_lower) |
    (roosevelt$politicians_open_lower == "roosevelt" & roosevelt$party_open_q == "Democrat")
  expect_equal(roosevelt$politican_clean, ifelse(franklin, "Franklin D. Roosevelt", "Theodore Roosevelt"))
  expect_equal(roosevelt$party_name, ifelse(franklin, "Democrat", "Republican"))
})

test_that("The paper gives the number of people in each Study 1 analysis", {
  completed <- rio::import(here::here("data", "turk", "clean_names.dta")) |>
    dplyr::filter(dem_ex_mc != "", rep_ex_mc != "")
  text <- paste(readLines(here::here("ms", "main.tex")), collapse = " ")
  expect_match(text, paste("recruited", dplyr::n_distinct(completed$uniqid), "survey participants"), fixed = TRUE)
  expect_match(text, paste("open-ended analysis uses", dplyr::n_distinct(w1$ResponseId)), fixed = TRUE)
})

test_that("The ideology table uses every scored Study 2 mention", {
  scored <- sum(!is.na(s2$df_er_open_w2$recipient.cfscore.dyn_prop))
  observations <- grep("Observations", readLines(here::here("tabs", "table_si_ideology.tex")), value = TRUE)
  expect_match(observations, format(scored, big.mark = ","), fixed = TRUE)
})

test_that("Tables 2 and 4 have a row for contemporaneous politicians", {
  for (file in c("table_2.tex", "table_4.tex")) {
    expect_true(any(grepl("^Contemporaneous", readLines(here::here("tabs", file)))))
  }
})

test_that("Answers go to the person named, not to someone whose name they contain", {
  coded <- dplyr::distinct(s2$df_er_open_w2, politicians_open_lower, politican_clean) |> tibble::deframe()
  expect_equal(coded[["ron desantos"]], "Ron DeSantis")
  expect_equal(coded[["george santos"]], "George Santos")
  expect_equal(coded[["condoleezza rice"]], "Condoleezza Rice")
  expect_equal(coded[["herman cain"]], "Herman Cain")
  expect_equal(coded[["harry truman"]], "Harry Truman")
  expect_equal(coded[["jeffries"]], "Hakeem Jeffries")
  # Relatives of politicians are not politicians
  expect_true(all(is.na(coded[c("michelle obama", "jill biden", "hunter biden")])))
  expect_true(all(is.na(w1$name[w1$politician_as_entered %in% "michelle obama"])))
  jeb <- dplyr::filter(w1, politician_as_entered == "jeb bush")
  expect_true(all(jeb$name_prop == "jeb bush"))
})

test_that("The shares in the paper match the data", {
  shares <- s2$df_er_open_w2 |>
    dplyr::filter(!is.na(politican_clean_count)) |>
    dplyr::count(party_name, politican_clean) |>
    dplyr::mutate(share = sprintf("(%.1f\\%%)", 100 * n / sum(n)), .by = party_name)
  text <- paste(readLines(here::here("ms", "main.tex")), collapse = " ")
  cited <- c("Joseph Biden", "Barack Obama", "Kamala Harris", "Donald Trump", "Ron DeSantis", "Nikki Haley")
  for (name in cited) {
    expect_match(text, paste(name, shares$share[shares$politican_clean == name]), fixed = TRUE)
  }
})

test_that("The media table covers everyone named, and the paper cites its size", {
  attributes <- readr::read_csv(here::here("data", "politicians", "w1_attributes.csv"), show_col_types = FALSE)
  named <- unique(gsub("[.]", "", tolower(stats::na.omit(w1$name_prop))))
  expect_setequal(attributes$name, named)
  observations <- grep("Observations", readLines(here::here("tabs", "table_5.tex")), value = TRUE)
  expect_match(observations, as.character(length(named) - 3L), fixed = TRUE)
})

test_that("Tables 2 and 4 treat politicians as a sample", {
  extremity <- function(file) {
    rows <- readLines(here::here("tabs", file))
    expect_true(any(grepl("^Politicians & ", rows)))
    grep("^Extremity", rows, value = TRUE)
  }
  # With so few politicians, extremity is not distinguishable from zero
  expect_no_match(extremity("table_2.tex"), "*", fixed = TRUE)
  expect_no_match(extremity("table_4.tex"), "*", fixed = TRUE)
})

test_that("Each George Bush carries his own score", {
  score <- function(who) unique(w1$recipient.cfscore.dyn_prob[w1$name_prop %in% who])
  archive <- rio::import(here::here("data", "turk", "names_scores.dta"))
  expect_equal(score("george w bush"), archive$cfscoresdyn[archive$name == "george w bush"], tolerance = 1e-6)
  expect_gt(score("george h. w. bush"), score("george w bush"))
})

test_that("Al Gore picks are not filed under Harry Reid", {
  counts <- readRDS(here::here("data", "build", "study1_closed.rds")) |>
    dplyr::filter(selected == 1) |>
    dplyr::count(politician)
  expect_equal(counts$n[match(c("Al Gore", "Harry Reid"), counts$politician)], c(36, 14))
})

test_that("Every Study 1 politician in the 2013 score file is scored, however few their donors", {
  archive <- rio::import(here::here("data", "turk", "names_scores.dta"))
  byrd <- unique(w1$recipient.cfscore.dyn_prob[w1$name_prop %in% "robert byrd"])
  expect_equal(byrd, archive$cfscoresdyn[archive$name == "robert byrd"], tolerance = 1e-6)
})

test_that("The score-choice table starts from the published specifications", {
  recall_order <- function(file) {
    row <- grep("^ *Recall order .*third = 0\\) +&", readLines(here::here("tabs", file)), value = TRUE)
    trimws(strsplit(row, "&")[[1]][-1])
  }
  choices <- recall_order("table_si_score_choice.tex")
  expect_length(choices, 5)
  expect_equal(choices[1], recall_order("table_1.tex")[1])
  expect_equal(choices[4], recall_order("table_3.tex")[1])
})
