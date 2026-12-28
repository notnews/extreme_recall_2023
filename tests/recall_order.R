source("scripts/recall_order.R")

# A one-unit fitted coefficient must compare the first and third slots.
x <- inverse_order(1:3)
stopifnot(identical(x, c(1, 0.5, 0)), inherits(try(inverse_order(0:2), silent = TRUE), "try-error"))
fit <- lm(c(0.7, 0.6, 0.5) ~ x)
stopifnot(abs(coef(fit)[2] - 0.2) < 1e-12)

# Three mentions of A and one of B imply a 3:1 split, even with unequal scores.
labels <- c("A", "A", "A", "B", "ambiguous", NA)
scores <- c(2, 2, 2, 1, 2, NA)
out <- allocate_scores(labels, scores, "ambiguous", c(A = 2, B = 1))
stopifnot(identical(out, c(2, 2, 2, 1, 1.75, NA_real_)))
stopifnot(identical(out, rev(allocate_scores(rev(labels), rev(scores),
                                            "ambiguous", c(A = 2, B = 1)))))

labels <- c("Bill", "Hillary", "Clinton", "Senior", "Junior", "Bush", NA)
raw <- c(-1, -2, -2, 1, 2, 2, 100)
out <- recall_extremity(labels, raw,
                        c(rep("Democrat", 3), rep("Republican", 4)),
                        c(Senior = 1, Junior = 2), c(Bill = -1, Hillary = -2))
stopifnot(identical(out$recipient.cfscore.dyn_scaled_prop_comb,
                    c(0, 1, 0.5, 0, 1, 0.5, NA_real_)),
          identical(out$recipient.cfscore.dyn_scaled_moderate_comb,
                    c(0, 1, 0, 0, 1, 0, NA_real_)),
          identical(out$recipient.cfscore.dyn_scaled_extreme_comb,
                    c(0, 1, 1, 0, 1, 1, NA_real_)))
