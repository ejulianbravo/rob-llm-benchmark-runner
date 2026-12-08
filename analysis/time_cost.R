# Processing time and API cost per study, for each model (protocol: secondary
# outcomes). Read from the run log; nothing here calls a model.
#
# Cost is calculated from the token counts each provider returned, at the list
# prices in config/models.yaml. Cache discounts are not applied (cached input is
# priced as ordinary input), so the figure is an upper bound on what was billed;
# the cached-token counts are reported beside it. Where a model has a higher
# price above an input size (GPT-6.2 Sol, 272K input tokens), that price is used
# for those calls.
#
# Only answered calls (status "ok") count towards time and cost per study. Failed
# attempts are counted separately; they save no output and most return no token
# counts.

call_cost_usd <- function(input_tokens, output_tokens, model) {
  long <- !is.null(model$price_long_threshold_tokens) & !is.na(input_tokens) &
    input_tokens >= (model$price_long_threshold_tokens %||% Inf)
  pin <- ifelse(long, model$price_long_input_usd_per_m %||% NA, model$price_input_usd_per_m)
  pout <- ifelse(long, model$price_long_output_usd_per_m %||% NA, model$price_output_usd_per_m)
  (input_tokens * pin + output_tokens * pout) / 1e6
}

time_and_cost <- function(run_log, models_file = "config/models.yaml") {
  log <- if (is.character(run_log)) utils::read.csv(run_log, stringsAsFactors = FALSE) else run_log
  models <- yaml::read_yaml(models_file)$models
  names(models) <- vapply(models, `[[`, "", "label")
  num <- function(x) suppressWarnings(as.numeric(x))
  log$input_tokens <- num(log$input_tokens); log$output_tokens <- num(log$output_tokens)
  log$cache_read_tokens <- num(log$cache_read_tokens); log$duration_s <- num(log$duration_s)
  log$cost_usd <- NA_real_
  for (m in intersect(unique(log$model_label), names(models))) {
    i <- log$model_label == m
    log$cost_usd[i] <- call_cost_usd(log$input_tokens[i], log$output_tokens[i], models[[m]])
  }
  log$arm <- vapply(log$model_label, function(m) models[[m]]$arm %||% NA_character_, "")
  groups <- split(log, list(log$instrument, log$model_label, log$run_number), drop = TRUE)
  out <- lapply(groups, function(g) {
    ok <- g[g$status %in% "ok", ]
    q <- function(x, p) if (length(stats::na.omit(x))) unname(stats::quantile(x, p, na.rm = TRUE)) else NA
    data.frame(instrument = g$instrument[1], model = g$model_label[1], arm = g$arm[1],
               run = g$run_number[1], studies_answered = length(unique(ok$study_id)),
               failed_attempts = sum(!g$status %in% "ok"),
               duration_s_median = q(ok$duration_s, .5), duration_s_q1 = q(ok$duration_s, .25),
               duration_s_q3 = q(ok$duration_s, .75),
               input_tokens_mean = mean(ok$input_tokens, na.rm = TRUE),
               cache_read_tokens_mean = mean(ok$cache_read_tokens, na.rm = TRUE),
               output_tokens_mean = mean(ok$output_tokens, na.rm = TRUE),
               cost_usd_per_study_mean = mean(ok$cost_usd, na.rm = TRUE),
               cost_usd_total = sum(ok$cost_usd, na.rm = TRUE))
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out[order(out$instrument, out$arm, out$model, out$run), ]
}
