# ROBINS-I and ROBINS-E: the confounding domains each model treated as
# important, side by side with the source review's list (decision log D153).
#
# Both tools ask the reviewer to list the important confounding domains before
# assessing, and Domain 1 rests on that list (for example ROBINS-I 1.4: did the
# analysis control for all the important confounding domains?). The models
# make the list themselves ("confounding_domains", each with whether the
# study's analysis controlled for it). They are not given the source review's
# list. This lets a Domain 1 disagreement be traced to a different list or to
# a different reading of the analysis.
#
# Presentation is descriptive:
#   confounders_wide()        one row per study: the source review's list
#                             (where reported) and each model's list, with
#                             Domain 1 judgements alongside.
#   confounders_coding_sheet() one row per study and model, to code by hand
#                             whether the model's list matches the review's:
#                             same / partly / different / not_reported.
# Lists are free text, so the comparison cannot be decided by script.
# Limit: where the source review did not report its list, only the models can
# be compared with each other.
#
# Inputs:
#   tab       a parsed ROBINS-I or ROBINS-E table (parse_outputs()$tables$robinsi)
#   reviewer  data frame: study_id, confounding_domains (text, as reported),
#             source_location; empty or NA = not reported.

CONFOUNDER_MATCH_VALUES <- c("same", "partly", "different", "not_reported")

confounders_reviewer_template <- function(study_ids) {
  data.frame(study_id = study_ids, confounding_domains = NA_character_,
             source_location = NA_character_, stringsAsFactors = FALSE)
}

confounders_wide <- function(tab, reviewer = NULL, run = 1) {
  tab <- tab[tab$run_number == run, , drop = FALSE]
  models <- sort(unique(tab$model_label))
  out <- data.frame(study_id = sort(unique(tab$study_id)), stringsAsFactors = FALSE)
  rv <- if (!is.null(reviewer)) reviewer$confounding_domains[match(out$study_id, reviewer$study_id)] else NA
  rv <- trimws(as.character(rv)); rv[is.na(rv) | !nzchar(rv)] <- "not reported"
  out$reviewers <- rv
  for (m in models) {
    k <- match(paste(out$study_id, m), paste(tab$study_id, tab$model_label))
    out[[m]] <- tab$confounding_domains[k]
    out[[paste0(m, "_n")]] <- tab$n_confounding_domains[k]
    out[[paste0(m, "_d1")]] <- tab$d1[k]
  }
  out
}

confounders_coding_sheet <- function(tab, reviewer = NULL, run = 1) {
  tab <- tab[tab$run_number == run, , drop = FALSE]
  out <- tab[, c("study_id", "model_label", "d1", "confounding_domains"), drop = FALSE]
  rv <- if (!is.null(reviewer)) reviewer$confounding_domains[match(out$study_id, reviewer$study_id)] else NA
  rv <- trimws(as.character(rv)); rv[!is.na(rv) & !nzchar(rv)] <- NA
  out$reviewers_confounding_domains <- rv
  out$list_match <- ifelse(is.na(rv), "not_reported", NA_character_)
  out$coder <- NA_character_
  out$notes <- NA_character_
  out[order(out$study_id, out$model_label), ]
}
