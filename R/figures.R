# Figures 3 and 6: predicted extremity of recalled politicians, by the party of
# the politician and of the respondent, with 95% intervals clustered by
# respondent. `center` is the middle of a y-axis covering a quarter of the scale.
plot_partisanship <- function(data, center) {
  model <- fixest::feols(extremity ~ party * partisan, data = data, cluster = ~ResponseId)
  cells <- tidyr::expand_grid(
    party = c("Democrat", "Republican"),
    partisan = c("Democrat", "Republican")
  )
  predicted <- dplyr::bind_cols(cells, predict(model, newdata = cells, interval = "confidence"))
  print(predicted)

  ggplot2::ggplot(predicted, ggplot2::aes(party, fit, color = partisan)) +
    ggplot2::geom_pointrange(
      ggplot2::aes(ymin = ci_low, ymax = ci_high),
      position = ggplot2::position_dodge(width = 0.1)
    ) +
    ggplot2::coord_cartesian(ylim = center + c(-0.125, 0.125)) +
    ggplot2::scale_color_manual(values = c(Democrat = "blue", Republican = "red")) +
    ggplot2::labs(
      x = "Political party of the politician",
      y = "Extremity",
      color = "Partisanship of the respondent"
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(legend.position = "bottom")
}
