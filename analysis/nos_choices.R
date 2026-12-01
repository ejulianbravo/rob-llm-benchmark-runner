# NOS: the choices the scale leaves to the reviewer, and how they relate to the
# stars (decision log D143, D151-D152).
#
# The Newcastle-Ottawa Scale leaves four choices to the reviewer: the most
# important factor for comparability, the additional factor, the follow-up
# length that is long enough for the outcome to occur, and the loss to
# follow-up that is still adequate (the last two for the cohort form only).
# Making these choices is part of the task, so the models make them
# (review_choices) and are not given the source reviews' choices.
#
# Items are therefore reported in two groups:
#   rule-based items      S1-S4 and OE1 (cohort form); S1-S4, OE1-OE3
#                         (case-control form). Analysed as usual.
#   choice-dependent      C (comparability: main and additional factor);
#   items                 OE2 (follow-up long enough) and OE3 (adequacy of
#                         follow-up), cohort form only.
#
# Presentation:
#   1. nos_choices_wide(): one table per study, one row per choice, columns:
#      source reviewers' choice (where reported) and each model's choice.
#   2. nos_coding_sheet(): a sheet to code by hand, for each study and model,
#      whether the model's choice matches the reviewers' (yes / no /
#      not_reported). The choices are free text, so the match cannot be
#      decided by script.
#   3. nos_choice_star_table(): for each model and choice-dependent item, a
#      2 x 2 count: choice matched the reviewers' (yes/no) by star matched the
#      reference (yes/no), plus the count where the reviewers did not report
#      their choice. This shows whether a disagreement goes with a different
#      choice or with a different reading of the report.
# Limit: most source reviews did not report their choices (D143). Where they
# did not, the table can show only whether the models agree with each other.
#
# Inputs:
#   nos        the parsed NOS table (parse_outputs()$tables$nos)
#   reviewer   data frame: study_id plus one column per choice id (see
#              NOS_CHOICES); empty or NA = not reported. Start from
#              nos_reviewer_template().
#   reference  the human reference NOS table, with study_id and the same
#              <item>_stars columns as the model table.

NOS_CHOICES <- c("comparability_main_factor", "comparability_additional_factor",
                 "followup_long_enough", "adequate_followup")

# Which choices each choice-dependent item rests on.
NOS_CHOICE_ITEMS <- list(
  C   = c("comparability_main_factor", "comparability_additional_factor"),
  OE2 = "followup_long_enough",
  OE3 = "adequate_followup"
)

NOS_MATCH_VALUES <- c("yes", "no", "not_reported")

nos_reviewer_template <- function(study_ids) {
  out <- data.frame(study_id = study_ids, stringsAsFactors = FALSE)
  for (ch in NOS_CHOICES) out[[ch]] <- NA_character_
  out$source_location <- NA_character_
  out
}

blank_na <- function(x) { x <- trimws(as.character(x)); x[!is.na(x) & !nzchar(x)] <- NA; x }

# 1. Choices side by side: one row per study and choice.
nos_choices_wide <- function(nos, reviewer = NULL, run = 1) {
  nos <- nos[nos$run_number == run, , drop = FALSE]
  models <- sort(unique(nos$model_label))
  rows <- list()
  for (sid in sort(unique(nos$study_id))) {
    for (ch in NOS_CHOICES) {
      r <- data.frame(study_id = sid, choice = ch, stringsAsFactors = FALSE)
      rv <- if (!is.null(reviewer)) blank_na(reviewer[[ch]][reviewer$study_id == sid]) else character()
      r$reviewers <- if (length(rv) && !is.na(rv[1])) rv[1] else "not reported"
      for (m in models) {
        v <- nos[[paste0("choice_", ch)]][nos$study_id == sid & nos$model_label == m]
        r[[m]] <- if (length(v)) v[1] else NA_character_
      }
      rows[[length(rows) + 1]] <- r
    }
  }
  do.call(rbind, rows)
}

# 2. Coding sheet: one row per study and model; match_* columns are filled by hand.
#    Where the reviewers did not report a choice, match_* is pre-filled "not_reported";
#    for the case-control form the follow-up choices do not apply (NA).
nos_coding_sheet <- function(nos, reviewer = NULL, run = 1) {
  nos <- nos[nos$run_number == run, , drop = FALSE]
  out <- nos[, c("study_id", "model_label", "form"), drop = FALSE]
  for (ch in NOS_CHOICES) {
    rv <- if (!is.null(reviewer)) blank_na(reviewer[[ch]][match(out$study_id, reviewer$study_id)]) else rep(NA_character_, nrow(out))
    out[[paste0("reviewers_", ch)]] <- rv
    out[[paste0("model_", ch)]] <- nos[[paste0("choice_", ch)]]
    m <- ifelse(is.na(rv), "not_reported", NA_character_)
    if (ch %in% c("followup_long_enough", "adequate_followup")) m[out$form %in% "case-control"] <- NA
    out[[paste0("match_", ch)]] <- m
  }
  out$coder <- NA_character_
  out$notes <- NA_character_
  out[order(out$study_id, out$model_label), ]
}

# Combine the coded matches of the choices an item rests on:
# any "no" -> "no"; else any "not_reported" -> "not_reported"; else all "yes" -> "yes".
combine_match <- function(m) {
  m <- m[!is.na(m)]
  if (!length(m)) return(NA_character_)
  bad <- setdiff(m, NOS_MATCH_VALUES)
  if (length(bad)) stop("Unexpected match value(s): ", paste(unique(bad), collapse = ", "))
  if (any(m == "no")) "no" else if (any(m == "not_reported")) "not_reported" else "yes"
}

# 3. Choice match by star agreement, per model and choice-dependent item.
nos_choice_star_table <- function(coded, nos, reference, run = 1) {
  nos <- nos[nos$run_number == run, , drop = FALSE]
  rows <- list()
  for (k in seq_len(nrow(coded))) {
    sid <- coded$study_id[k]; m <- coded$model_label[k]; form <- coded$form[k]
    for (item in names(NOS_CHOICE_ITEMS)) {
      if (item != "C" && form %in% "case-control") next
      col <- paste0(tolower(item), "_stars")
      model_star <- nos[[col]][nos$study_id == sid & nos$model_label == m]
      ref_star <- reference[[col]][reference$study_id == sid]
      if (!length(model_star) || !length(ref_star)) next
      ms <- suppressWarnings(as.numeric(model_star[1])); rs <- suppressWarnings(as.numeric(ref_star[1]))
      choice <- combine_match(unlist(coded[k, paste0("match_", NOS_CHOICE_ITEMS[[item]])]))
      rows[[length(rows) + 1]] <- data.frame(
        study_id = sid, model_label = m, item = item, choice_matched = choice,
        star_matched = if (is.na(ms) || is.na(rs)) NA else ms == rs, stringsAsFactors = FALSE)
    }
  }
  long <- do.call(rbind, rows)
  if (is.null(long)) return(NULL)
  long$star_matched <- ifelse(is.na(long$star_matched), "missing", ifelse(long$star_matched, "yes", "no"))
  long$choice_matched[is.na(long$choice_matched)] <- "not_coded"
  counts <- stats::aggregate(list(n = rep(1L, nrow(long))),
                             long[, c("model_label", "item", "choice_matched", "star_matched")], sum)
  counts[order(counts$model_label, counts$item, counts$choice_matched, counts$star_matched), ]
}
