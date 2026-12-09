# Bring the reference tables and the parsed model tables into one long table
# of pairs: one row per study, unit (domain, item or overall), model and run,
# with the reference value and the model value on the same scale.
#
# Inputs
#   dataset_dir  the frozen benchmark (release_slim): data/<inst>/<inst>_assessments.csv
#                and data/<inst>/studies_<inst>.csv
#   model_tables list of parsed model tables by instrument (parse_outputs()$tables),
#                possibly combined over several run logs
#   models       model labels expected (e.g. c("claude", "gpt", "gemini"))
#   runs         run numbers expected (1, 2)
#
# Every expected (study, model, run) gets rows even when the model output is
# missing or unreadable; its values are then NA (missing rating).

load_reference <- function(dataset_dir, instrument) {
  f <- file.path(dataset_dir, "data", instrument, sprintf("%s_assessments.csv", instrument))
  utils::read.csv(f, stringsAsFactors = FALSE, na.strings = "", encoding = "UTF-8", colClasses = "character")
}

load_study_table <- function(dataset_dir, instrument) {
  f <- file.path(dataset_dir, "data", instrument, sprintf("studies_%s.csv", instrument))
  utils::read.csv(f, stringsAsFactors = FALSE, na.strings = "", encoding = "UTF-8", colClasses = "character")
}

# Units (columns) per instrument and level.
unit_columns <- function(instrument) {
  sc <- SCALES[[instrument]]
  switch(instrument,
    nos = list(item_one = paste0(sc$items_one, "_stars"), item_c = "c_stars"),
    probast = list(domain = sc$domains, overall = "overall_rob",
                   app_domain = sc$app_domains, app_overall = "overall_app"),
    list(domain = sc$domains, overall = "overall"))
}

build_pairs <- function(instrument, ref, studies, mod, models, runs) {
  cols <- unit_columns(instrument)
  ref <- ref[match(studies$study_id, ref$study_id), , drop = FALSE]
  grid <- expand.grid(study_id = studies$study_id, model_label = models, run_number = runs,
                      stringsAsFactors = FALSE)
  key_mod <- paste(mod$study_id, mod$model_label, mod$run_number)
  out <- list()
  for (lvl in names(cols)) for (col in cols[[lvl]]) {
    k <- match(paste(grid$study_id, grid$model_label, grid$run_number), key_mod)
    raw_m <- if (col %in% names(mod)) mod[[col]][k] else rep(NA, nrow(grid))
    read_ok <- !is.na(k) & (if (is.null(mod$parse_status)) TRUE else mod$parse_status[k] %in% "read")
    raw_m[!read_ok] <- NA
    raw_r <- ref[[col]][match(grid$study_id, ref$study_id)]
    if (instrument == "nos") {
      mx <- if (col == "c_stars") 2 else 1
      r <- to_stars(raw_r, mx); m <- to_stars(raw_m, mx)
    } else {
      r <- to_scale(raw_r, instrument); m <- to_scale(raw_m, instrument)
    }
    out[[length(out) + 1]] <- data.frame(
      instrument = instrument, level = lvl, unit = sub("_stars$", "", col),
      study_id = grid$study_id, model_label = grid$model_label, run_number = grid$run_number,
      source_id = ref$source_id[match(grid$study_id, ref$study_id)],
      ref = r, mod = m, mod_raw = raw_m, output_present = read_ok, stringsAsFactors = FALSE)
  }
  p <- do.call(rbind, out)
  st <- studies[match(p$study_id, studies$study_id), ]
  p$cochrane_source <- grepl("_C_", p$source_id)
  p$issues <- ref$issues[match(p$study_id, ref$study_id)]
  p$effect_stated <- if (!is.null(st$effect_of_interest)) st$effect_of_interest else NA
  p$report_year <- suppressWarnings(as.integer(st$report_year))
  if ("effect_of_interest" %in% names(mod)) {
    k <- match(paste(p$study_id, p$model_label, p$run_number), key_mod)
    p$effect_model <- mod$effect_of_interest[k]
  } else p$effect_model <- NA
  if (instrument == "nos") p$form <- st$variant_or_form
  p
}

# The reference's calculated overall (dataset column), for the sensitivity
# analysis "calculated instead of published overall".
reference_calculated_overall <- function(instrument, ref) {
  col <- if (instrument == "probast") "overall_rob_calculated" else "overall_calculated"
  stats::setNames(to_scale(ref[[col]], instrument), ref$study_id)
}

# The model's calculated overall, from its own domain judgements.
model_calculated_overall <- function(pairs, instrument) {
  d <- pairs[pairs$level == "domain", ]
  key <- paste(d$study_id, d$model_label, d$run_number)
  tapply(seq_len(nrow(d)), key, function(i) overall_from_domains(d$mod[i], instrument))
}
