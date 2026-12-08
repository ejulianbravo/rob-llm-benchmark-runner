# Statistical analysis of the benchmark runs, as prespecified in the protocol
# (Statistical analysis, Reproducibility, Disagreement analysis; decision log
# D102-D107, D124-D127, D154-D155).
#
# Usage (after the benchmark runs; nothing here calls a model):
#   for (f in c(list.files("R", pattern = "\\.R$", full.names = TRUE), list.files("parse", pattern = "\\.R$", full.names = TRUE),
#               list.files("analysis", pattern = "\\.R$", full.names = TRUE))) source(f)
#   res <- parse_outputs("outputs/run_log.csv")
#   out <- run_analysis(dataset_dir = "<release_slim>", model_tables = res$tables,
#                       out_dir = "results")
#
# Everything is within instrument except the exploratory pooled summary.
# Two arms (D171): top-tier models (main arm) and mid-tier models (second arm),
# analysed the same way; results carry an `arm` column. Run 1 is primary; run 2 is reported alongside, for the primary and secondary
# analyses and the sensitivity analyses (Edward, D163). Per-unit estimates,
# same-target subsets and the high-risk classification use run 1. Confidence intervals: cluster
# bootstrap (source reviews, then studies within sources), 5,000 replicates,
# seed 20261115, percentile intervals.
#
# Statistics: Cohen's kappa (primary), Gwet's AC2/AC1, Brennan-Prediger (PABAK
# with two categories; its multi-category form otherwise), exact agreement.
# Weights: linear for RoB 2, ROBINS-I and ROBINS-E; none for PROBAST (nominal)
# and for the seven one-star NOS items; linear for NOS comparability (0-2).
#
# Missing ratings (no output, unreadable output, value outside the scale): left
# out of the agreement statistics (complete case) and reported as a rate; two
# sensitivity analyses include them. ROBINS-I "No information" is a valid
# answer: pairs with it on either side are left out of the statistics and
# counted separately.
#
# The sample-size projection is in sample_size.R.


ANALYSIS_SETTINGS <- list(B = 5000, seed = 20261115,
                          models = c("claude", "gpt", "gemini", "sonnet", "sol", "flash"),
                          # arm of each model (D171): top tier is the main arm
                          arm = c(claude = "top", gpt = "top", gemini = "top",
                                  sonnet = "mid", sol = "mid", flash = "mid"),
                          runs = c(1, 2),
                          # sensitivity analyses: sources and flags named in the dataset
                          nos_source_7stars = "SRC_NOS_S2_002",
                          robinse_uniform_source = "SRC_ROBINSE_O_004",
                          rob2_low_res_flag = "low_resolution_figure",
                          # training cut-off year per model, for the exploratory analysis:
                          # GPT-6.2 Astra 18 May 2026 and Claude Fable 5.2 June 2026 (providers'
                          # pages); Gemini 4 Argon not published, so its release date
                          # (30 September 2026) is used as an upper bound (Edward, D170)
                          # Mid tier: GPT-6.2 Sol 1 June 2026 (OpenAI page); Claude Sonnet 5.5
                          # June 2026 (to confirm on Anthropic's page); Gemini 3.8 Flash not
                          # published, release date (2 September 2026) used as an upper bound.
                          cutoff_year = c(claude = 2026, gpt = 2026, gemini = 2026,
                                          sonnet = 2026, sol = 2026, flash = 2026))

# rbind for data frames whose columns differ; missing columns are filled with NA.
bind_fill <- function(lst) {
  lst <- Filter(Negate(is.null), lst)
  if (!length(lst)) return(NULL)
  cols <- unique(unlist(lapply(lst, names)))
  do.call(rbind, lapply(lst, function(x) { for (k in setdiff(cols, names(x))) x[[k]] <- NA; x[cols] }))
}

weights_for <- function(instrument, level, unit = NULL) {
  if (instrument == "probast") return("identity")
  if (instrument == "nos") return(if (identical(level, "item_c")) "linear" else "identity")
  "linear"
}

levels_for <- function(instrument, level) {
  if (instrument == "nos") return(if (level == "item_c") c(0, 1, 2) else c(0, 1))
  SCALES[[instrument]]$levels
}

# ROBINS-I: "No information" on either side -> left out of the statistics.
drop_no_info <- function(p) {
  ni <- (p$ref %in% "No information") | (p$mod %in% "No information")
  p$ref[ni] <- NA; p$mod[ni] <- NA
  p
}

result_rows <- function(stats, ...) {
  lab <- list(...)
  for (k in names(lab)) stats[[k]] <- lab[[k]]
  stats[, c(names(lab), setdiff(names(stats), names(lab)))]
}

agree <- function(p, instrument, level, B, seed, weights = NULL, lv = NULL, ...) {
  p <- drop_no_info(p)
  w <- weights %||% weights_for(instrument, level)
  lv <- lv %||% levels_for(instrument, level)
  result_rows(agreement_stats(p, lv, w, B, seed), instrument = instrument, level = level,
              weights = w, ...)
}

# Worst case for missing model ratings: the category furthest from the reference
# (nominal PROBAST: any other category, here the first one that differs).
worst_case <- function(ref, lv, ordered) {
  vapply(ref, function(r) {
    if (is.na(r)) return(NA_character_)
    if (!ordered) return(as.character(lv[lv != r][1]))
    i <- match(r, lv); as.character(if (i - 1 >= length(lv) - i) lv[1] else lv[length(lv)])
  }, "", USE.NAMES = FALSE)
}

run_analysis <- function(dataset_dir, model_tables, out_dir = NULL, settings = ANALYSIS_SETTINGS) {
  B <- settings$B; seed <- settings$seed
  R <- list()       # agreement results (long)
  other <- list()   # other tables
  add <- function(x) R[[length(R) + 1]] <<- x
  all_pairs <- list()

  for (inst in names(SCALES)) {
    ref <- load_reference(dataset_dir, inst)
    st <- load_study_table(dataset_dir, inst)
    mod <- model_tables[[inst]] %||% data.frame(study_id = character(), model_label = character(),
                                                 run_number = integer())
    P <- build_pairs(inst, ref, st, mod, settings$models, settings$runs)
    all_pairs[[inst]] <- P
    ordered <- isTRUE(SCALES[[inst]]$ordered)

    for (m in settings$models) for (run in settings$runs) {
      pm <- P[P$model_label == m & P$run_number == run, ]
      tag <- function(...) list(model = m, run = run, ...)
      main_levels <- if (inst == "nos") c("item_one", "item_c") else c("domain", "overall")
      if (inst == "probast") main_levels <- c(main_levels, "app_domain", "app_overall")

      # Primary (domain / items) and secondary levels
      for (lvl in main_levels) {
        add(do.call(agree, c(list(pm[pm$level == lvl, ], inst, lvl, B, seed),
                             tag(analysis = if (lvl %in% c("domain", "item_one", "item_c")) "primary" else "secondary",
                                 unit = "pooled", subset = "all"))))
      }
      if (run == 1) {   # per-unit and NOS secondary analyses: run 1

      # Per domain / item
      for (lvl in intersect(main_levels, c("domain", "app_domain", "item_one", "item_c"))) {
        for (u in unique(pm$unit[pm$level == lvl])) {
          add(do.call(agree, c(list(pm[pm$level == lvl & pm$unit == u, ], inst, lvl, B, seed),
                               tag(analysis = "per_unit", unit = u, subset = "all"))))
        }
      }

      if (inst == "nos") {
        # Exact agreement across all eight items
        p8 <- pm[pm$level %in% c("item_one", "item_c"), ]
        st8 <- function(d) c(exact = mean(d$ref == d$mod, na.rm = TRUE))
        x <- cluster_boot(p8[!is.na(p8$ref) & !is.na(p8$mod), ], st8, B, seed)
        add(result_rows(x, instrument = inst, level = "all_items", weights = "none", model = m, run = run,
                        analysis = "secondary", unit = "pooled", subset = "all"))
        # Total stars: mean absolute difference and ICC(A,1)
        tot <- stats::aggregate(cbind(ref, mod) ~ study_id + source_id, data = p8, FUN = sum, na.action = na.pass)
        complete <- tapply(!is.na(p8$ref) & !is.na(p8$mod), p8$study_id, all)
        tot <- tot[complete[tot$study_id], ]
        stt <- function(d) c(mean_abs_diff = mean(abs(d$ref - d$mod)), icc_a1 = icc_a1(d$ref, d$mod))
        add(result_rows(cluster_boot(tot, stt, B, seed), instrument = inst, level = "total_stars",
                        weights = "none", model = m, run = run, analysis = "secondary", unit = "total",
                        subset = "complete studies"))
      }
      }

      # Sensitivity analyses
      lvl1 <- if (inst == "nos") "item_one" else "domain"
      sens <- function(p, label, at_level = lvl1, ...) add(do.call(agree, c(list(p, inst, at_level, B, seed, ...),
                                                    tag(analysis = "sensitivity", unit = "pooled", subset = label))))
      if (inst != "nos") {
        po <- pm[pm$level == "overall", ]
        calc <- reference_calculated_overall(inst, ref)
        po$ref <- unname(calc[po$study_id])
        sens(po, "reference calculated overall", at_level = "overall")
      }
      if (inst == "nos") {
        keep <- pm$source_id != settings$nos_source_7stars
        sens(pm[keep & pm$level == "item_one", ], "without the >=7-star source")
        sens(pm[keep & pm$level == "item_c", ], "without the >=7-star source", at_level = "item_c")
      }
      if (inst == "robinse") sens(pm[pm$level == "domain" & pm$source_id != settings$robinse_uniform_source, ],
                                  "without the uniform-pattern source")
      if (inst == "rob2") sens(pm[pm$level == "domain" & !grepl(settings$rob2_low_res_flag, pm$issues %||% ""), ],
                               "without low-resolution figure studies")
      if (ordered) sens(pm[pm$level == "domain", ], "quadratic weights", weights = "quadratic")
      if (inst == "nos") sens(pm[pm$level == "item_c", ], "quadratic weights", at_level = "item_c", weights = "quadratic")
      if (inst == "probast") sens(pm[pm$level == "domain", ], "unclear as intermediate (linear weights)",
                                  weights = "linear", lv = c("Low", "Unclear", "High"))
      # Missing ratings included
      pmiss <- drop_no_info(pm[pm$level == lvl1, ])
      pmiss <- pmiss[!is.na(pmiss$ref), ]
      stx <- function(d) c(exact = mean(!is.na(d$mod) & d$ref == d$mod))
      add(result_rows(cluster_boot(pmiss, stx, B, seed), instrument = inst, level = lvl1, weights = "none",
                      model = m, run = run, analysis = "sensitivity", unit = "pooled",
                      subset = "missing counted as disagreement"))
      pw <- pmiss
      lv <- levels_for(inst, lvl1)
      wc <- worst_case(as.character(pw$ref), as.character(lv), ordered || inst == "nos")
      pw$mod <- ifelse(is.na(pw$mod), if (inst == "nos") as.numeric(wc) else wc, pw$mod)
      sens(pw, "missing given the worst category")

      if (run != 1) next   # same-target subsets and high-risk classification: run 1; sensitivity analyses: both runs
      # Same-target subsets (beside the main results)
      if (inst %in% c("rob2", "robinsi")) {
        add(do.call(agree, c(list(pm[pm$level == "domain" & pm$cochrane_source, ], inst, "domain", B, seed),
                             tag(analysis = "same_target", unit = "pooled", subset = "Cochrane sources"))))
        add(do.call(agree, c(list(pm[pm$level == "overall" & pm$cochrane_source, ], inst, "overall", B, seed),
                             tag(analysis = "same_target", unit = "pooled", subset = "Cochrane sources"))))
      }
      if (inst == "rob2") {
        d2 <- pm[pm$level == "domain" & pm$unit == "d2", ]
        stated <- !is.na(d2$effect_stated) & d2$effect_stated != "not_stated"
        add(do.call(agree, c(list(d2[stated, ], inst, "domain", B, seed),
                             tag(analysis = "same_target", unit = "d2", subset = "effect of interest stated"))))
        add(do.call(agree, c(list(d2[!stated, ], inst, "domain", B, seed),
                             tag(analysis = "same_target", unit = "d2", subset = "effect of interest not stated"))))
        for (e in c("assignment", "adherence")) {
          add(do.call(agree, c(list(d2[d2$effect_model %in% e, ], inst, "domain", B, seed),
                               tag(analysis = "same_target", unit = "d2", subset = paste("model chose", e)))))
        }
      }

      # High-risk classification (not NOS)
      if (inst != "nos") {
        ph <- pm[pm$level == "domain", ]
        ph$ref_high <- is_high(ph$ref, inst); ph$mod_high <- is_high(ph$mod, inst)
        ni <- (ph$ref %in% "No information") | (ph$mod %in% "No information")
        ph$ref_high[ni] <- NA; ph$mod_high[ni] <- NA
        add(result_rows(sens_spec_stats(ph, B, seed), instrument = inst, level = "domain", weights = "none",
                        model = m, run = run, analysis = "high_risk", unit = "pooled", subset = "all"))
      }
    }

    # Run-to-run agreement (run 1 vs run 2, same model)
    if (all(c(1, 2) %in% settings$runs)) for (m in settings$models) {
      for (lvl in if (inst == "nos") c("item_one", "item_c") else c("domain", "overall")) {
        a <- P[P$model_label == m & P$run_number == 1 & P$level == lvl, ]
        b <- P[P$model_label == m & P$run_number == 2 & P$level == lvl, ]
        b <- b[match(paste(a$study_id, a$unit), paste(b$study_id, b$unit)), ]
        rr <- a; rr$ref <- a$mod; rr$mod <- b$mod
        add(do.call(agree, c(list(rr, inst, lvl, B, seed),
                             list(model = m, run = "1 vs 2", analysis = "run_to_run", unit = "pooled", subset = "all"))))
        if (lvl == "overall") {
          cc <- !is.na(rr$ref) & !is.na(rr$mod)
          other$run_change[[length(other$run_change) + 1]] <- data.frame(
            instrument = inst, model = m, measure = "overall changed between runs",
            proportion = mean(rr$ref[cc] != rr$mod[cc]), n = sum(cc))
        }
        if (lvl == "domain") {
          h1 <- is_high(rr$ref, inst); h2 <- is_high(rr$mod, inst); cc <- !is.na(h1) & !is.na(h2)
          other$run_change[[length(other$run_change) + 1]] <- data.frame(
            instrument = inst, model = m, measure = "domain judgement crossed the high-risk threshold",
            proportion = mean(h1[cc] != h2[cc]), n = sum(cc))
        }
      }
    }

    # Exploratory: exact agreement by publication year relative to each model's
    # training cut-off year (run 1, domain or item level); descriptive.
    for (m in settings$models) {
      cy <- unname(settings$cutoff_year[m])
      if (is.null(cy) || is.na(cy)) next
      pm <- drop_no_info(P[P$model_label == m & P$run_number == 1 & P$level %in% c("domain", "item_one", "item_c"), ])
      pm <- pm[!is.na(pm$ref) & !is.na(pm$mod) & !is.na(pm$report_year), ]
      for (g in c("before cut-off year", "cut-off year or later")) {
        x <- if (g == "before cut-off year") pm[pm$report_year < cy, ] else pm[pm$report_year >= cy, ]
        other$by_cutoff[[length(other$by_cutoff) + 1]] <- data.frame(
          instrument = inst, model = m, group = g, n_studies = length(unique(x$study_id)),
          n_pairs = nrow(x), exact = if (nrow(x)) mean(as.character(x$ref) == as.character(x$mod)) else NA)
      }
    }

    # Missing ratings, "No information", ROBINS-E "Low (except ...)"
    for (m in settings$models) for (run in settings$runs) {
      pm <- P[P$model_label == m & P$run_number == run & P$level %in% c("domain", "item_one", "item_c"), ]
      other$missing[[length(other$missing) + 1]] <- data.frame(
        instrument = inst, model = m, run = run,
        expected_ratings = nrow(pm), missing = sum(is.na(pm$mod)),
        missing_rate = mean(is.na(pm$mod)),
        outputs_missing_or_unreadable = length(unique(pm$study_id[!pm$output_present])),
        no_information = sum(pm$mod %in% "No information"),
        low_except_confounding = count_low_except(pm$mod_raw))
    }

    # Model's own overall vs overall calculated from its domains (not NOS)
    if (inst != "nos") {
      calc <- model_calculated_overall(P, inst)
      po <- P[P$level == "overall", ]
      po$calc <- unname(calc[paste(po$study_id, po$model_label, po$run_number)])
      for (m in settings$models) for (run in settings$runs) {
        x <- po[po$model_label == m & po$run_number == run & !is.na(po$mod) & !is.na(po$calc), ]
        other$consistency[[length(other$consistency) + 1]] <- data.frame(
          instrument = inst, model = m, run = run, check = "own overall = overall from own domains",
          agreement = if (nrow(x)) mean(x$mod == x$calc) else NA, n = nrow(x))
      }
    }

    # RoB 2 and ROBINS-E: direct domain judgements vs the official algorithm
    # applied to the model's own signalling answers
    if (inst %in% c("rob2", "robinse")) {
      nd <- length(SCALES[[inst]]$domains)
      for (k in seq_len(nrow(mod))) {
        r <- mod[k, ]
        if (!identical(r$parse_status, "read")) next
        for (d in seq_len(nd)) {
          qc <- grep(sprintf("^q%d_", d), names(mod), value = TRUE)
          a <- stats::setNames(as.character(unlist(r[qc])), sub("_", ".", sub("^q", "", qc)))
          a <- a[!is.na(a) & nzchar(a)]
          alg <- if (inst == "rob2") {
            eff <- if (is.null(r$effect_of_interest) || is.na(r$effect_of_interest)) "assignment" else r$effect_of_interest
            rob2_algorithm(paste0("D", d), a, eff)
          } else {
            v <- if (d == 1 && !is.null(r$d1_variant)) r$d1_variant else NULL
            robinse_algorithm(paste0("D", d), a, v)
          }
          other$algorithm[[length(other$algorithm) + 1]] <- data.frame(
            instrument = inst, study_id = r$study_id, model = r$model_label, run = r$run_number,
            domain = paste0("D", d), direct = to_scale(r[[paste0("d", d)]], inst),
            algorithm = to_scale(alg, inst), stringsAsFactors = FALSE)
        }
      }
    }
  }

  # Algorithm-derived domain judgements (RoB 2, ROBINS-E), run 1: how often they
  # equal the model's direct judgements, and their agreement with the reference
  # beside the direct judgements.
  if (length(other$algorithm)) {
    alg <- bind_fill(other$algorithm)
    other$algorithm_consistency <- do.call(rbind, lapply(split(alg, list(alg$instrument, alg$model, alg$run), drop = TRUE), function(x) {
      cc <- !is.na(x$direct) & !is.na(x$algorithm)
      data.frame(instrument = x$instrument[1], model = x$model[1], run = x$run[1],
                 n_domains = nrow(x), n_algorithm_missing = sum(is.na(x$algorithm)),
                 direct_equals_algorithm = if (any(cc)) mean(x$direct[cc] == x$algorithm[cc]) else NA)
    }))
    for (inst in intersect(c("rob2", "robinse"), unique(alg$instrument))) {
      P2 <- all_pairs[[inst]]
      P2 <- P2[P2$level == "domain" & P2$run_number == 1, ]
      P2$alg <- alg$algorithm[match(paste(inst, P2$study_id, P2$model_label, 1, toupper(P2$unit)),
                                    paste(alg$instrument, alg$study_id, alg$model, alg$run, alg$domain))]
      for (m in settings$models) {
        pa <- P2[P2$model_label == m, ]; pa$mod <- pa$alg
        add(do.call(agree, c(list(pa, inst, "domain", B, seed),
                             list(model = m, run = 1, analysis = "algorithm_derived", unit = "pooled", subset = "all"))))
      }
    }
    other$algorithm <- alg
  }

  # Exploratory: pooled across instruments (strata = instrument in the bootstrap)
  pool <- bind_fill(lapply(names(all_pairs), function(i) {
    p <- all_pairs[[i]]; p <- p[p$run_number == 1 & p$level %in% c("domain", "item_one", "item_c"), ]
    p$ref <- as.character(p$ref); p$mod <- as.character(p$mod); p
  }))
  pool$source_id <- paste(pool$instrument, pool$source_id)
  pool$study_id <- paste(pool$instrument, pool$study_id)
  for (m in settings$models) {
    pp <- pool[pool$model_label == m, ]
    hr <- pp[pp$instrument != "nos", ]
    hr$ref_h <- mapply(function(v, i) if (is.na(v) || v == "No information") NA else v %in% SCALES[[i]]$high, hr$ref, hr$instrument)
    hr$mod_h <- mapply(function(v, i) if (is.na(v) || v == "No information") NA else v %in% SCALES[[i]]$high, hr$mod, hr$instrument)
    hr$ref <- ifelse(is.na(hr$ref_h), NA, ifelse(hr$ref_h, "high", "not high"))
    hr$mod <- ifelse(is.na(hr$mod_h), NA, ifelse(hr$mod_h, "high", "not high"))
    x <- agreement_stats(hr, c("not high", "high"), "identity", B, seed, strata = "instrument")
    add(result_rows(x, instrument = "pooled (4 instruments)", level = "domain", weights = "identity", model = m,
                    run = 1, analysis = "exploratory_pooled", unit = "high vs not high", subset = "all"))
    ex <- pp[!is.na(pp$ref) & !is.na(pp$mod) & pp$ref != "No information" & pp$mod != "No information", ]
    stx <- function(d) c(exact = mean(d$ref == d$mod))
    add(result_rows(cluster_boot(ex, stx, B, seed, strata = "instrument"), instrument = "pooled (5 instruments)",
                    level = "domain or item", weights = "none", model = m, run = 1, analysis = "exploratory_pooled",
                    unit = "exact agreement", subset = "all"))
  }

  # Cross-tabulations of model and reference ratings: every instrument, level and
  # domain or item, both runs; missing ratings shown as "(missing)".
  other$crosstabs <- bind_fill(lapply(all_pairs, function(p) {
    if (!nrow(p)) return(NULL)
    p$ref <- ifelse(is.na(p$ref), "(missing)", as.character(p$ref))
    p$mod <- ifelse(is.na(p$mod), "(missing)", as.character(p$mod))
    x <- stats::aggregate(list(n = rep(1L, nrow(p))),
                          p[, c("instrument", "model_label", "run_number", "level", "unit", "ref", "mod")],
                          FUN = sum)
    names(x)[names(x) == "model_label"] <- "model"; names(x)[names(x) == "run_number"] <- "run"
    x[order(x$model, x$run, x$level, x$unit, x$ref, x$mod), ]
  }))

  results <- bind_fill(R)
  # arm of each model; comparisons between arms, like those between models, are
  # descriptive: estimates and CIs side by side (D125, D171)
  results$arm <- unname(settings$arm[as.character(results$model)])
  tables <- lapply(other, function(x) if (is.data.frame(x)) x else bind_fill(x))
  out <- c(list(agreement = results), tables, list(pairs = bind_fill(lapply(all_pairs, function(p) {
    p$ref <- as.character(p$ref); p$mod <- as.character(p$mod); p }))))
  if (!is.null(out_dir)) {
    dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
    for (n in names(out)) utils::write.csv(out[[n]], file.path(out_dir, paste0(n, ".csv")), row.names = FALSE)
    # R and package versions, settings and seed, as the protocol requires
    writeLines(c(utils::capture.output(print(settings)), "", utils::capture.output(utils::sessionInfo())),
               file.path(out_dir, "session_info.txt"))
  }
  out
}

# Disagreement review sample (D155): per instrument, a seeded draw of n studies
# from those with at least one disagreement (domain or item level, run 1, any
# model; missing ratings and "No information" pairs do not count as
# disagreements). If fewer than n qualify, all are taken.
review_sample <- function(pairs, n_per_instrument = 6, seed = 20261115) {
  p <- pairs[pairs$run_number == 1 & pairs$level %in% c("domain", "item_one", "item_c"), ]
  p <- p[!is.na(p$ref) & !is.na(p$mod) & p$ref != "No information" & p$mod != "No information", ]
  dis <- unique(p[as.character(p$ref) != as.character(p$mod), c("instrument", "study_id")])
  set.seed(seed)
  out <- lapply(split(dis, dis$instrument), function(d) {
    ids <- sort(unique(d$study_id))
    pick <- if (length(ids) <= n_per_instrument) ids else ids[sample.int(length(ids), n_per_instrument)]
    data.frame(instrument = d$instrument[1], study_id = pick, eligible = length(ids))
  })
  do.call(rbind, out)
}

# Exploratory: agreement on signalling questions where the reference reports
# them (ROBINS-I: 9 studies; PROBAST: 10 studies), run 1, exact agreement
# per model, descriptive (no CI).
normalise_answer <- function(x) {
  x <- toupper(trimws(as.character(x)))
  map <- c("YES" = "Y", "PROBABLY YES" = "PY", "PROBABLY NO" = "PN", "NO" = "N", "NO INFORMATION" = "NI")
  ifelse(x %in% names(map), map[x], x)
}

signalling_agreement <- function(dataset_dir, model_tables, models = ANALYSIS_SETTINGS$models) {
  out <- list()
  for (inst in c("robinsi", "probast")) {
    ref <- load_reference(dataset_dir, inst); mod <- model_tables[[inst]]
    if (is.null(mod)) next
    qcols <- grep("^q[0-9]+_[0-9]+$", names(ref), value = TRUE)
    for (m in models) {
      mm <- mod[mod$model_label == m & mod$run_number == 1 & mod$parse_status %in% "read", ]
      for (q in qcols) {
        r <- normalise_answer(ref[[q]]); names(r) <- ref$study_id
        has <- !is.na(r) & r != ""
        if (!any(has) || !(q %in% names(mm))) next
        v <- normalise_answer(mm[[q]][match(names(r)[has], mm$study_id)])
        out[[length(out) + 1]] <- data.frame(instrument = inst, model = m, question = q,
                                             n = sum(!is.na(v)), exact = mean(v == r[has], na.rm = TRUE))
      }
    }
  }
  do.call(rbind, out)
}
