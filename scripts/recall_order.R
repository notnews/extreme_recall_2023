# Tables 1 and 3 compare the first slot (1) with the third (0).
inverse_order <- function(position) {
  stopifnot(all(position %in% 1:3))
  (3 - position) / 2
}

# Use the same proportions as the unambiguous mentions in this wave.
# For a linear model with the score as outcome, the weighted score integrates
# over allocations without making the estimate depend on row order.
allocate_scores <- function(label, score, ambiguous, candidates) {
  stopifnot(length(label) == length(score), length(candidates) == 2L,
            !is.null(names(candidates)), !anyDuplicated(names(candidates)))
  score[is.na(label)] <- NA_real_
  known <- match(label, names(candidates))
  score[!is.na(known)] <- candidates[known[!is.na(known)]]
  if (ambiguous %in% label) {
    weights <- tabulate(known, nbins = 2L)
    stopifnot(sum(weights) > 0L)
    score[label %in% ambiguous] <- weighted.mean(candidates, weights)
  }
  score
}

# All allocations share endpoints defined by the same unambiguous scores.
recall_extremity <- function(label, score, party, bush, clinton) {
  proportional <- allocate_scores(label, score, "Bush", bush)
  proportional <- allocate_scores(label, proportional, "Clinton", clinton)
  moderate <- extreme <- proportional
  moderate[label %in% "Bush"] <- bush[1]
  extreme[label %in% "Bush"] <- bush[2]
  moderate[label %in% "Clinton"] <- clinton[1]
  extreme[label %in% "Clinton"] <- clinton[2]

  # Larger positive Republican and more negative Democratic scores are
  # further in the party's direction, even for scores across zero.
  stopifnot(all(party %in% c("Democrat", "Republican")))
  direction <- ifelse(party == "Democrat", -1, 1)
  limits <- range(direction * moderate, direction * extreme, na.rm = TRUE)
  scale_score <- function(x) scales::rescale(direction * x, from = limits)
  tibble::tibble(
    recipient.cfscore.dyn_scaled_prop_comb = scale_score(proportional),
    recipient.cfscore.dyn_scaled_moderate_comb = scale_score(moderate),
    recipient.cfscore.dyn_scaled_extreme_comb = scale_score(extreme)
  )
}

plot_recall_scores <- function(score, party) {
  data <- na.omit(data.frame(score, party))
  means <- aggregate(score ~ party, data, mean)
  ggplot(data, aes(x = score, fill = party)) +
    geom_histogram(position = "identity", bins = 30, alpha = 0.55) +
    geom_vline(data = means, aes(xintercept = score, color = party), linetype = "dashed") +
    scale_fill_manual(values = c(Democrat = "blue", Republican = "red")) +
    scale_color_manual(values = c(Democrat = "blue", Republican = "red")) +
    theme_bw() +
    labs(x = "Extremity", y = "Count", fill = NULL, color = NULL,
         caption = "Dashed lines mark the party means.") +
    theme(legend.position = "top")
}
