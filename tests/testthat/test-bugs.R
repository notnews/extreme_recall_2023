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
  expect_true(all(bush_ambig$name_extreme == "george w bush"))
  expect_true(all(bush_ambig$name_moderate == "george h. w. bush"))
  expect_true(all(bush_ambig$name_prop %in% c("george w bush", "george h. w. bush")))
})

test_that("Study 1 leaves politicians named for the wrong party unscored", {
  excluded <- dplyr::filter(w1, is.na(name))
  expect_true(all(c("bill clinton", "hillary", "bush") %in% excluded$politician_as_entered))
  scored <- c("name_prop", "name_moderate", "name_extreme", "extremity")
  expect_contains(names(excluded), scored)
  expect_true(all(is.na(excluded[scored])))
})

test_that("moderate <= prop <= extreme means hold in both studies and parties", {
  for (p in c("Democrat", "Republican")) {
    sub1 <- dplyr::filter(w1, party_name == p)
    m_mod1 <- mean(sub1$extremity_moderate, na.rm = TRUE)
    m_prop1 <- mean(sub1$extremity, na.rm = TRUE)
    m_ext1 <- mean(sub1$extremity_extreme, na.rm = TRUE)
    expect_lt(m_mod1, m_prop1)
    expect_lt(m_prop1, m_ext1)

    sub2 <- dplyr::filter(s2$df_er_open_w2, party_open_q == p)
    m_mod2 <- mean(sub2$extremity_moderate, na.rm = TRUE)
    m_prop2 <- mean(sub2$extremity, na.rm = TRUE)
    m_ext2 <- mean(sub2$extremity_extreme, na.rm = TRUE)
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
  scored <- c("extremity", "extremity_moderate",
              "extremity_extreme")
  expect_contains(names(open), scored)
  wrong <- dplyr::filter(open, !is.na(politican_clean), party_name != party_open_q)
  expect_true(all(c("Joseph Biden", "Donald Trump") %in% wrong$politican_clean))
  expect_true(all(is.na(wrong[scored])))
  expect_false(any(c("chuck hagel", "orin hatch") %in% w1$name))
})

test_that("Healey, Youngkin and Hutchinson are not linked to other candidates", {
  ids <- readr::read_csv(here::here("data", "politicians", "politician_dime_ids.csv"), show_col_types = FALSE)
  id <- \(who) ids$bonica.rid[ids$politician == who]
  expect_equal(id("Maura Healey"), "cand175167")
  expect_equal(id("Asa Hutchinson"), "cand5364")
  expect_equal(id("Glenn Youngkin"), NA_character_)
})

test_that("A score comes from the last real campaign before the survey", {
  source(here::here("R", "dime.R"), local = TRUE)
  row <- function(cycle, donors, cfscore, race = cycle, id = "x") {
    tibble::tibble(bonica.rid = id, cycle = cycle, fecyear = race, seat = "state:governor", num.givers = donors,
                   recipient.cfscore.dyn = cfscore, cand.gender = "F", party_name = "Democrat")
  }
  ids <- tibble::tibble(politician = "A", bonica.rid = c("x", "y"))
  pick <- function(..., through = 2012) score_politicians(dplyr::bind_rows(...), ids, through)$cfscore
  # Few donors, money for an old campaign, a cycle after the survey, a second ID, two races
  expect_equal(pick(row(2004, 900, 1.2), row(2012, 24, 0.3)), 1.2)
  expect_equal(pick(row(2004, 900, 1.2), row(2006, 170, 0.3, race = 2004)), 1.2)
  expect_equal(pick(row(2004, 900, 1.2), row(2014, 900, 0.3)), 1.2)
  expect_equal(pick(row(2004, 900, 1.2), row(2010, 900, 0.3, id = "y")), 0.3)
  expect_equal(pick(row(2010, 30, 1.2), row(2010, 900, 0.3)), 0.3)
  # Money raised between two races counts
  expect_equal(pick(row(2010, 900, 1.2), row(2012, 170, 0.3, race = 2010), row(2014, 9, 0.8), through = 2014), 0.3)
  # but a race after the survey does not make an old campaign current
  expect_equal(pick(row(2010, 900, 1.2), row(2012, 170, 0.3, race = 2010), row(2016, 900, 0.8)), 1.2)
  expect_equal(pick(row(2010, 24, 1.2)), NA_real_)
})

test_that("Politicians who left politics are scored on their last race", {
  scores <- readRDS(here::here("data", "build", "politicians.rds"))
  cycle <- function(study, who) unique(scores$cycle[scores$study == study & scores$politician == who])
  for (study in 1:2) {
    expect_equal(cycle(study, "George W. Bush"), 2004)
    expect_equal(cycle(study, "George H. W. Bush"), 1992)
    expect_equal(cycle(study, "Bill Clinton"), 1996)
  }
  expect_equal(cycle(1, "Pat Buchanan"), 2000)
  expect_equal(cycle(1, "Mitt Romney"), 2012)
  expect_equal(cycle(2, "Mitt Romney"), 2020)
  expect_equal(cycle(2, "Sarah Palin"), 2006)
})

test_that("Both studies take their scores from the shared file", {
  scores <- readRDS(here::here("data", "build", "politicians.rds"))
  expect_from_file <- function(names, cfscore, study) {
    file <- scores[scores$study == study, ]
    expect_equal(unname(cfscore), file$cfscore[match(names, file$name)])
  }
  expect_from_file(w1$name_prop, w1$cfscore, 1)
  expect_from_file(s2$df_er_open_w2$politican_clean_prop, s2$df_er_open_w2$cfscore, 2)
  expect_from_file(s2$df_closed_long_w2$politicians_closed, s2$df_closed_long_w2$cfscore, 2)
  # Only the script that builds the file reads DIME
  scripts <- list.files(here::here("scripts"), full.names = TRUE)
  reads_dime <- vapply(scripts, \(file) any(grepl("read_dime|dime_recipients", readLines(file))), logical(1))
  expect_equal(basename(scripts[reads_dime]), "00_politicians.R")
})

test_that("Marianne Williamson counts and is scored as a Democrat", {
  named <- dplyr::filter(s2$df_er_open_w2, politican_clean == "Marianne Williamson")
  expect_equal(nrow(named), 3L)
  expect_equal(unique(named$party_name), "Democrat")
  expect_equal(named$politican_clean_count, named$politican_clean)
  expect_equal(unique(unname(named$cfscore)), -1.164)
})

test_that("Study 1 closed-ended and open-ended politicians have the same extremity", {
  closed <- readRDS(here::here("data", "build", "study1_closed.rds")) |>
    dplyr::ungroup() |>
    dplyr::distinct(name = gsub(".", "", tolower(politician), fixed = TRUE), extremity) |>
    tidyr::drop_na()
  open <- dplyr::distinct(dplyr::ungroup(w1), name = gsub(".", "", tolower(name_prop), fixed = TRUE), extremity)
  matched <- dplyr::inner_join(closed, open, by = "name", suffix = c("", "_open"))
  expect_gt(nrow(matched), 20)
  expect_equal(unname(matched$extremity), unname(matched$extremity_open))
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
  expect_equal(sum(!is.na(s2$df_closed_long_w2$extremity)), 28 * 733)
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
  scored <- sum(!is.na(s2$df_er_open_w2$cfscore))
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
  named <- unique(stats::na.omit(w1$name_prop))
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

test_that("Al Gore picks are not filed under Harry Reid", {
  counts <- readRDS(here::here("data", "build", "study1_closed.rds")) |>
    dplyr::filter(selected == 1) |>
    dplyr::count(politician)
  expect_equal(counts$n[match(c("Al Gore", "Harry Reid"), counts$politician)], c(36, 14))
})

test_that("The score-choice table starts from Table 1", {
  recall_order <- function(file) {
    row <- grep("^ *Recall order .*third = 0\\) +&", readLines(here::here("tabs", file)), value = TRUE)
    trimws(strsplit(row, "&")[[1]][2])
  }
  expect_equal(recall_order("table_si_score_choice.tex"), recall_order("table_1.tex"))
})

test_that("Each politician's facts are coded once and agree with the published coding", {
  facts <- readRDS(here::here("data", "build", "politicians.rds"))
  expect_equal(anyDuplicated(facts[c("study", "name")]), 0L)
  office <- \(study, who) unique(facts$office[facts$study == study & facts$politician == who])
  expect_equal(office(1, "Joe Biden"), "vice president")
  expect_equal(office(2, "Joe Biden"), "president")
  expect_equal(office(1, "John Kerry"), "secretary of state")
  expect_equal(office(2, "Mike Pence"), "vice president")
  # Presidential nominees are national politicians, whatever office they held
  state <- unique(facts$politician[facts$study == 1 & facts$state_or_local])
  expect_length(state, 21)
  expect_false("Mitt Romney" %in% state)
  # An ambiguous "Clinton" takes the gender of the person it was allocated to
  open <- s2$df_er_open_w2
  expect_equal(unique(open$politician_gender[open$politican_clean_prop %in% "Bill Clinton"]), "male")
  # Politicians on the closed-ended lists need every fact
  expect_false(anyNA(s2$df_closed_long_w2[c("office", "recent", "politician_gender", "politician_race")]))
})

test_that("Every answer is matched by the answers file", {
  answers <- readr::read_csv(here::here("data", "politicians", "answers.csv"), show_col_types = FALSE)
  open <- s2$df_er_open_w2
  expect_setequal(answers$answer[answers$study == 1], stats::na.omit(w1$politician_as_entered))
  expect_setequal(answers$answer[answers$study == 2], stats::na.omit(open$politicians_open_lower))
  named <- \(answer) unique(open$politican_clean[open$politicians_open_lower %in% answer])
  expect_equal(named("george w busch"), "George W Bush, unambiguous")
  expect_setequal(named("roosevelt"), c("Franklin D. Roosevelt", "Theodore Roosevelt"))
})

test_that("Ambiguous names are shared out as clear ones are", {
  source(here::here("R", "answers.R"), local = TRUE)
  set.seed(1)
  names <- rep(c("a", "b", "either", NA), c(3000, 1000, 4000, 10))
  shared <- suppressMessages(allocate_ambiguous(names, list(either = c("b", "a"))))
  drawn <- shared$prop[names %in% "either"]
  expect_equal(mean(drawn == "a"), 0.75, tolerance = 0.03)
  expect_true(all(shared$moderate[names %in% "either"] == "b"))
  expect_true(all(shared$extreme[names %in% "either"] == "a"))
  expect_equal(shared$prop[!names %in% "either"], names[!names %in% "either"])
})

test_that("DW-NOMINATE scores are for the right person and as of the survey", {
  scores <- readRDS(here::here("data", "build", "politicians.rds"))
  voteview <- readr::read_csv(here::here("data", "voteview", "HSall_members.csv.gz"), show_col_types = FALSE)
  score <- \(id) unique(voteview$nominate_dim1[voteview$icpsr == id])
  dw <- \(politician, study) unique(scores$dwnom1[scores$politician == politician & scores$study == study])
  # President, not Franklin D. Roosevelt Jr.
  expect_equal(dw("Franklin D. Roosevelt", 2), score(99899))
  # A senator last in Study 1, and president by Study 2
  expect_equal(dw("Joe Biden", 1), score(14101))
  expect_equal(dw("Joe Biden", 2), score(99913))
  # His son's record, not his, is in Voteview
  expect_true(is.na(dw("Adlai Stevenson", 1)))
  # In the Senate only after Study 1
  expect_true(is.na(dw("Mitt Romney", 1)))
})
