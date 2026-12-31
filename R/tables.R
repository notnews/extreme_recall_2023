# Shared layout for the two tables on the closed-ended lists (Tables 2 and 4)

options(
  modelsummary_factory_latex = "kableExtra",
  modelsummary_format_numeric_latex = "plain"
)

save_closed_ended_table <- function(models, coef_names, title, label, file) {
  names(models) <- paste0("(", seq_along(models), ")")
  # The other random intercept is for politicians
  groups <- lapply(models, lme4::ngrps)
  respondents <- lapply(groups, \(n) as.character(n[["ResponseId"]]))
  politicians <- lapply(groups, \(n) as.character(n[names(n) != "ResponseId"]))

  modelsummary::modelsummary(
    models,
    output = "latex",
    booktabs = TRUE,
    linesep = "",
    title = paste0(title, "\\label{", label, "}"),
    effects = "fixed",
    coef_map = coef_names,
    estimate = "{estimate}{stars}",
    stars = c("*" = .05, "**" = .01, "***" = .001),
    gof_map = data.frame(raw = "nobs", clean = "Observations", fmt = 0),
    add_rows = rbind(data.frame(term = "Respondents", respondents), data.frame(term = "Politicians", politicians)),
    fmt = 2,
    escape = FALSE
  ) |>
    kableExtra::footnote(
      general_title = "",
      general = paste(
        "Note: Hierarchical linear probability models with random intercepts for respondents and politicians.",
        "The outcome is whether a respondent selected a politician from a given list.",
        "The reference category for most recent office is president.",
        "Standard errors in parentheses. P-values use Satterthwaite degrees of freedom. *** p < 0.001, ** p < 0.01, * p < 0.05."
      ),
      footnote_as_chunk = TRUE,
      threeparttable = TRUE
    ) |>
    as.character() |>
    writeLines(file)
}
