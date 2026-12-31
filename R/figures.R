# Figures 1 and 4: share of each party's mentions, by politician
plot_mentions <- function(shares) {
  shares |>
    dplyr::mutate(
      politician = politician |>
        stringr::str_replace("Hillary Clinton, ambiguous", "Clinton") |>
        stringr::str_replace("John F. Kennedy ambiguous", "Kennedy") |>
        stringr::str_replace("George W Bush, ambiguous", "Bush") |>
        stringr::str_remove(", unambiguous") |>
        stringr::str_replace("Mc(conn|dan|comb)", \(x) paste0("Mc", stringr::str_to_title(stringr::str_sub(x, 3)))),
      party = paste(dplyr::if_else(party == "Democrat", "Democratic", "Republican"), "Party")
    ) |>
    ggplot2::ggplot(ggplot2::aes(share, reorder(politician, share), color = party)) +
    ggplot2::geom_point() +
    ggplot2::facet_wrap(~party, scales = "free_y") +
    ggplot2::scale_x_continuous(labels = scales::percent, limits = c(0, 0.4)) +
    ggplot2::scale_color_manual(values = c("Democratic Party" = "blue", "Republican Party" = "#f8766d")) +
    ggplot2::labs(x = "Share of the party's mentions", y = NULL) +
    ggplot2::theme_bw() +
    ggplot2::theme(legend.position = "none")
}

# Figures 3 and 6: predicted extremity of recalled politicians, by the party of
# the politician and of the respondent, with 95% intervals clustered by
# respondent. The y-axis covers a quarter of the scale in both, centered on the
# estimates.
plot_partisanship <- function(data) {
  model <- fixest::feols(extremity ~ party * partisan, data = data, cluster = ~ResponseId)
  cells <- tidyr::expand_grid(
    party = c("Democrat", "Republican"),
    partisan = c("Democrat", "Republican")
  )
  predicted <- dplyr::bind_cols(cells, predict(model, newdata = cells, interval = "confidence"))
  print(predicted)
  y_axis <- mean(range(predicted$ci_low, predicted$ci_high)) + c(-0.125, 0.125)
  stopifnot(predicted$ci_low >= y_axis[1], predicted$ci_high <= y_axis[2])

  ggplot2::ggplot(predicted, ggplot2::aes(party, fit, color = partisan)) +
    ggplot2::geom_pointrange(
      ggplot2::aes(ymin = ci_low, ymax = ci_high),
      position = ggplot2::position_dodge(width = 0.1)
    ) +
    ggplot2::coord_cartesian(ylim = y_axis) +
    ggplot2::scale_color_manual(values = c(Democrat = "blue", Republican = "red")) +
    ggplot2::labs(
      x = "Political party of the politician",
      y = "Extremity",
      color = "Partisanship of the respondent"
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(legend.position = "bottom")
}

# Offices of recalled politicians, as a share of mentions. One row per mention.
plot_offices <- function(mentions) {
  mentions |>
    tidyr::drop_na(office) |>
    dplyr::count(office) |>
    dplyr::mutate(share = n / sum(n)) |>
    ggplot2::ggplot(ggplot2::aes(share, reorder(stringr::str_to_sentence(office), share))) +
    ggplot2::geom_col() +
    ggplot2::scale_x_continuous(labels = scales::percent) +
    ggplot2::labs(x = "Share of mentions", y = "Office") +
    ggplot2::theme_bw()
}
