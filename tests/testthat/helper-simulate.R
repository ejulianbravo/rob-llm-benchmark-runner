# Simulated benchmark for testing the analysis scripts: same layout and column
# names as the frozen dataset (release_slim/data), random values. No real
# reference ratings are used.

simulate_benchmark <- function(dir, seed = 1, n = 30) {
  set.seed(seed)
  sim_src <- function(inst) paste0("SRC_", toupper(inst), c("_C_001", "_O_002", "_O_003", "_O_004", "_O_005"))[
    sample(1:5, n, replace = TRUE)]
  mk_study <- function(inst) {
    d <- data.frame(study_id = sprintf("%s_%03d", toupper(inst), 1:n), instrument = inst,
                    report_year = sample(1995:2025, n, TRUE), stringsAsFactors = FALSE)
    if (inst %in% c("rob2", "robinsi", "robinse")) d$effect_of_interest <- sample(c("not_stated", "assignment", "adherence"), n, TRUE, c(.8, .1, .1))
    if (inst == "nos") d$variant_or_form <- sample(c("cohort", "case-control"), n, TRUE)
    d
  }
  models <- c("claude", "gpt", "gemini")
  tables <- list()
  for (inst in names(SCALES)) {
    dir.create(file.path(dir, "data", inst), recursive = TRUE, showWarnings = FALSE)
    st <- mk_study(inst)
    ref <- data.frame(study_id = st$study_id, source_id = sim_src(inst), issues = NA, stringsAsFactors = FALSE)
    if (inst == "rob2") ref$issues[1:4] <- "figure_read_visually;low_resolution_figure"
    sc <- SCALES[[inst]]
    noisy <- function(v, lv, p = 0.3) ifelse(runif(length(v)) < p, sample(lv, length(v), TRUE), v)
    if (inst == "nos") {
      for (it in sc$items_one) ref[[paste0(it, "_stars")]] <- sample(0:1, n, TRUE, c(.2, .8))
      ref$c_stars <- sample(0:2, n, TRUE, c(.1, .4, .5))
    } else {
      cols <- c(sc$domains, sc$app_domains)
      for (d in cols) ref[[d]] <- sample(sc$levels, n, TRUE)
      if (inst == "robinsi") ref$d3[1] <- "No information"
      oc <- if (inst == "probast") "overall_rob" else "overall"
      ref[[oc]] <- apply(ref[, sc$domains], 1, overall_from_domains, instrument = inst)
      ref[[paste0(oc, "_calculated")]] <- ref[[oc]]
      if (inst == "probast") { ref$overall_app <- apply(ref[, sc$app_domains], 1, overall_from_domains, instrument = inst)
                               ref[1:10, c(sc$app_domains, "overall_app")] <- NA
                               ref$q1_1 <- c(sample(c("Yes", "Probably yes", "No"), 10, TRUE), rep(NA, n - 10)) }
      if (inst == "robinsi") ref$q1_4 <- c(sample(c("PY", "N", "PN"), 9, TRUE), rep(NA, n - 9))
    }
    utils::write.csv(ref, file.path(dir, "data", inst, sprintf("%s_assessments.csv", inst)), row.names = FALSE, na = "")
    utils::write.csv(st, file.path(dir, "data", inst, sprintf("studies_%s.csv", inst)), row.names = FALSE, na = "")
    # model tables: reference plus noise, both runs
    rows <- list()
    for (m in models) for (run in 1:2) {
      x <- ref; x$model_label <- m; x$run_number <- run; x$parse_status <- "read"
      if (inst == "nos") {
        for (it in sc$items_one) x[[paste0(it, "_stars")]] <- noisy(x[[paste0(it, "_stars")]], 0:1)
        x$c_stars <- noisy(x$c_stars, 0:2)
      } else {
        for (d in c(sc$domains, sc$app_domains)) x[[d]] <- noisy(x[[d]], sc$levels)
        oc <- if (inst == "probast") "overall_rob" else "overall"
        x[[oc]] <- noisy(apply(x[, sc$domains], 1, overall_from_domains, instrument = inst), sc$levels, 0.1)
        if (inst == "probast") x$overall_app <- apply(x[, sc$app_domains], 1, overall_from_domains, instrument = inst)
      }
      if (inst %in% c("rob2", "robinsi")) x$effect_of_interest <- sample(c("assignment", "adherence"), n, TRUE, c(.9, .1))
      if (inst == "rob2") {
        qs <- c("1_1", "1_2", "1_3", "2_1", "2_2", "2_3", "2_4", "2_5", "2_6", "2_7", "3_1", "3_2", "3_3", "3_4",
                "4_1", "4_2", "4_3", "4_4", "4_5", "5_1", "5_2", "5_3")
        for (q in qs) x[[paste0("q", q)]] <- sample(c("Y", "PY", "PN", "N", "NI"), n, TRUE)
      }
      if (inst == "robinse") {
        x$d1[2] <- "Low (except for concerns about uncontrolled confounding)"
        x$d1_variant <- sample(c("a", "b"), n, TRUE)
        for (q in c(paste0("1_", 1:5), paste0("2_", 1:4), paste0("3_", 1:7), "4_1", "4_2", paste0("5_", 1:10),
                    paste0("6_", 1:3), paste0("7_", 1:5)))
          x[[paste0("q", q)]] <- sample(c("Y", "PY", "PN", "N", "NI", "WN", "SN", "WY", "SY"), n, TRUE)
      }
      x$parse_status[3] <- if (m == "gemini" && run == 1) "unreadable" else "read"
      rows[[length(rows) + 1]] <- x
    }
    tables[[inst]] <- do.call(rbind, rows)
  }
  tables
}
