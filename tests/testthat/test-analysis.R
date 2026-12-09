# Analysis scripts, tested on simulated data only (no benchmark results exist).

test_that("Agreement coefficients equal irrCAC 1.4", {
  skip_if_not_installed("irrCAC")
  set.seed(2)
  lv <- c("L", "S", "H", "V")
  for (w in c("identity", "linear", "quadratic")) {
    r <- sample(lv, 50, TRUE, prob = c(.5, .3, .15, .05)); m <- ifelse(runif(50) < .6, r, sample(lv, 50, TRUE))
    tb <- table(factor(r, lv), factor(m, lv)); W <- weight_matrix(4, w)
    a <- coefficients_2r(r, m, lv, w)
    expect_equal(unname(a["kappa"]), irrCAC::kappa2.table(tb, W)$coeff.val, tolerance = 1e-9)
    expect_equal(unname(a["ac"]), irrCAC::gwet.ac1.table(tb, W)$coeff.val, tolerance = 1e-9)
    expect_equal(unname(a["bp"]), irrCAC::bp2.table(tb, W)$coeff.val, tolerance = 1e-9)
  }
  # missing pairs dropped; exact agreement
  a <- coefficients_2r(c("L", "H", NA, "L"), c("L", "L", "H", NA), c("L", "H"))
  expect_equal(unname(a[c("n", "exact")]), c(2, 0.5))
})

test_that("ICC(A,1) equals irr::icc (two-way, agreement, single)", {
  skip_if_not_installed("irr")
  x <- c(7, 8, 9, 6, 8, 7, 9, 5); y <- c(7, 9, 9, 5, 8, 8, 8, 6)
  expect_equal(icc_a1(x, y), irr::icc(cbind(x, y), model = "twoway", type = "agreement", unit = "single")$value,
               tolerance = 1e-9)
})

test_that("Cluster bootstrap is reproducible and resamples whole studies", {
  d <- data.frame(source_id = rep(c("A", "B", "C"), each = 4), study_id = rep(paste0("S", 1:6), each = 2),
                  ref = rep(c("L", "H"), 6), mod = c(rep(c("L", "H"), 4), rep("L", 4)))
  st <- function(x) c(exact = mean(x$ref == x$mod), n = nrow(x))
  a <- cluster_boot(d, st, B = 50, seed = 7); b <- cluster_boot(d, st, B = 50, seed = 7)
  expect_identical(a, b)
  expect_equal(a$estimate[1], 10 / 12)
  expect_true(all(a$ci_low <= a$estimate | a$statistic == "n"))
})

test_that("Overall rules match the dataset's rules", {
  expect_equal(overall_from_domains(c("Low", "Some concerns", "Low"), "rob2"), "Some concerns")
  expect_equal(overall_from_domains(c("Low", "Low"), "rob2"), "Low")
  expect_equal(overall_from_domains(c("Low", "High", "Some concerns"), "rob2"), "High")
  expect_equal(overall_from_domains(c("Moderate", "No information"), "robinsi"), NA_character_)
  expect_equal(overall_from_domains(c("Serious", "No information"), "robinsi"), "Serious")
  expect_equal(overall_from_domains(c("Low", "Moderate"), "robinsi"), "Moderate")
  expect_equal(overall_from_domains(c("Some concerns", "Very high", "High"), "robinse"), "Very high")
  expect_equal(overall_from_domains(c("Low", "Unclear", "Low"), "probast"), "Unclear")
  expect_equal(overall_from_domains(c("Low", NA), "probast"), NA_character_)
})

test_that("RoB 2 algorithms give the expected judgements", {
  A <- function(...) c(...)
  expect_equal(rob2_algorithm("D1", A("1.1" = "Y", "1.2" = "Y", "1.3" = "N")), "Low")
  expect_equal(rob2_algorithm("D1", A("1.1" = "Y", "1.2" = "PY", "1.3" = "PY")), "Some concerns")
  expect_equal(rob2_algorithm("D1", A("1.1" = "N", "1.2" = "Y", "1.3" = "N")), "Some concerns")
  expect_equal(rob2_algorithm("D1", A("1.1" = "Y", "1.2" = "NI", "1.3" = "Y")), "High")
  expect_equal(rob2_algorithm("D1", A("1.1" = "Y", "1.2" = "N", "1.3" = "N")), "High")
  # D2 assignment
  expect_equal(rob2_algorithm("D2", A("2.1" = "N", "2.2" = "N", "2.6" = "Y")), "Low")
  expect_equal(rob2_algorithm("D2", A("2.1" = "Y", "2.2" = "Y", "2.3" = "Y", "2.4" = "Y", "2.5" = "N", "2.6" = "Y")), "High")
  expect_equal(rob2_algorithm("D2", A("2.1" = "Y", "2.2" = "N", "2.3" = "N", "2.6" = "N", "2.7" = "N")), "Some concerns")
  expect_equal(rob2_algorithm("D2", A("2.1" = "N", "2.2" = "N", "2.6" = "PN", "2.7" = "PY")), "High")
  # D2 adherence
  expect_equal(rob2_algorithm("D2", A("2.1" = "N", "2.2" = "N", "2.4" = "N", "2.5" = "N"), "adherence"), "Low")
  expect_equal(rob2_algorithm("D2", A("2.1" = "N", "2.2" = "N", "2.4" = "N", "2.5" = "Y", "2.6" = "Y"), "adherence"), "Some concerns")
  expect_equal(rob2_algorithm("D2", A("2.1" = "N", "2.2" = "N", "2.4" = "N", "2.5" = "Y", "2.6" = "N"), "adherence"), "High")
  expect_equal(rob2_algorithm("D2", A("2.1" = "N", "2.2" = "N", "2.4" = "NA", "2.5" = "NA"), "adherence"), "Low")
  expect_equal(rob2_algorithm("D2", A("2.1" = "Y", "2.2" = "N", "2.3" = "N", "2.4" = "N", "2.5" = "N", "2.6" = "N"), "adherence"), "High")
  # D3
  expect_equal(rob2_algorithm("D3", A("3.1" = "Y")), "Low")
  expect_equal(rob2_algorithm("D3", A("3.1" = "N", "3.2" = "N", "3.3" = "N")), "Low")
  expect_equal(rob2_algorithm("D3", A("3.1" = "N", "3.2" = "N", "3.3" = "Y", "3.4" = "N")), "Some concerns")
  expect_equal(rob2_algorithm("D3", A("3.1" = "N", "3.2" = "N", "3.3" = "Y", "3.4" = "PY")), "High")
  # D4
  expect_equal(rob2_algorithm("D4", A("4.1" = "Y", "4.2" = "N")), "High")
  expect_equal(rob2_algorithm("D4", A("4.1" = "N", "4.2" = "N", "4.3" = "N")), "Low")
  expect_equal(rob2_algorithm("D4", A("4.1" = "N", "4.2" = "NI", "4.3" = "N")), "Some concerns")
  expect_equal(rob2_algorithm("D4", A("4.1" = "N", "4.2" = "N", "4.3" = "Y", "4.4" = "Y", "4.5" = "N")), "Some concerns")
  expect_equal(rob2_algorithm("D4", A("4.1" = "N", "4.2" = "N", "4.3" = "Y", "4.4" = "Y", "4.5" = "Y")), "High")
  # D5
  expect_equal(rob2_algorithm("D5", A("5.1" = "Y", "5.2" = "N", "5.3" = "N")), "Low")
  expect_equal(rob2_algorithm("D5", A("5.1" = "N", "5.2" = "N", "5.3" = "N")), "Some concerns")
  expect_equal(rob2_algorithm("D5", A("5.1" = "Y", "5.2" = "PY", "5.3" = "N")), "High")
  # an answer the algorithm needs is missing
  expect_true(is.na(rob2_algorithm("D1", A("1.1" = "Y", "1.3" = "N"))))
})

test_that("Scales: text mapped to categories; out-of-range values missing", {
  expect_equal(to_scale(c(" low", "Some Concerns", "moderate", NA), "rob2"), c("Low", "Some concerns", NA, NA))
  expect_equal(to_scale("Low (except for concerns about uncontrolled confounding)", "robinse"), "Low")
  expect_equal(to_scale("No information", "robinsi"), "No information")
  expect_equal(to_stars(c("1", "2", "0.5", "x"), 1), c(1, NA, NA, NA))
  expect_equal(worst_case(c("Low", "High", "Some concerns"), c("Low", "Some concerns", "High"), TRUE),
               c("High", "Low", "Low"))
})

test_that("Full analysis runs on a simulated benchmark", {
  d <- withr::local_tempdir()
  tabs <- simulate_benchmark(d, seed = 3)
  s <- ANALYSIS_SETTINGS; s$B <- 10
  out <- run_analysis(d, tabs, out_dir = file.path(d, "results"), settings = s)
  a <- out$agreement
  # primary analysis present for every model and instrument, run 1 and 2
  pr <- a[a$analysis == "primary" & a$statistic == "kappa", ]
  expect_equal(nrow(pr), 6 * 2 * (4 + 2))   # 6 models x 2 runs x (4 instruments x 1 level + NOS x 2 levels)
  expect_setequal(unique(pr$arm), c("top", "mid"))
  expect_equal(unique(pr$arm[pr$model == "sonnet"]), "mid")
  expect_true(all(pr$weights[pr$instrument %in% c("rob2", "robinsi", "robinse")] == "linear"))
  expect_true(all(pr$weights[pr$instrument == "probast"] == "identity"))
  expect_setequal(unique(pr$level[pr$instrument == "nos"]), c("item_one", "item_c"))
  # ROBINS-I: the "No information" pair is left out
  ri <- a[a$analysis == "primary" & a$instrument == "robinsi" & a$statistic == "kappa" & a$run == 1, ]
  expect_true(all(ri$n_pairs <= 209))
  # Gemini run 1 has one unreadable output: its ratings are missing
  ms <- out$missing
  expect_equal(ms$outputs_missing_or_unreadable[ms$model == "gemini" & ms$run == 1 & ms$instrument == "rob2"], 1)
  expect_equal(ms$missing[ms$model == "claude" & ms$run == 1 & ms$instrument == "rob2"], 0)
  expect_equal(ms$low_except_confounding[ms$instrument == "robinse" & ms$model == "claude" & ms$run == 1], 1)
  # analyses that must exist
  for (an in c("per_unit", "secondary", "sensitivity", "same_target", "high_risk", "run_to_run",
               "algorithm_derived", "exploratory_pooled")) expect_true(an %in% a$analysis, info = an)
  expect_true(all(c("reference calculated overall", "quadratic weights", "missing counted as disagreement",
                    "missing given the worst category", "without the >=7-star source",
                    "without the uniform-pattern source", "without low-resolution figure studies",
                    "unclear as intermediate (linear weights)") %in% a$subset))
  expect_true(all(c("Cochrane sources", "effect of interest stated", "model chose assignment") %in% a$subset))
  expect_setequal(unique(a$run[a$analysis == "sensitivity"]), c("1", "2"))
  expect_equal(unique(a$run[a$analysis %in% c("same_target", "high_risk", "per_unit")]), "1")
  expect_true(file.exists(file.path(d, "results", "agreement.csv")))
  expect_setequal(unique(a$instrument[a$analysis == "algorithm_derived"]), c("rob2", "robinse"))
  expect_setequal(unique(out$algorithm_consistency$instrument), c("rob2", "robinse"))
  # review and extraction samples: 6 + 6 per instrument, disjoint, reproducible
  s1 <- draw_samples(d); s2 <- draw_samples(d)
  expect_identical(s1, s2)
  expect_true(all(table(s1$instrument, s1$sample) == 6))
  expect_equal(anyDuplicated(paste(s1$instrument, s1$study_id)), 0)
  # human-reference agreement: simulated reviewers on the review sample
  rv_ids <- s1$study_id[s1$sample == "review" & s1$instrument == "rob2"]
  ref <- load_reference(d, "rob2")
  rvt <- do.call(rbind, lapply(c("A", "B"), function(r) {
    x <- ref[match(rv_ids, ref$study_id), c("study_id", paste0("d", 1:5), "overall")]
    if (r == "B") x$d1 <- "High"
    x$reviewer <- r; x }))
  hr <- human_reference_agreement(d, list(rob2 = rvt), out$pairs, settings = s)
  ka <- hr[hr$comparison == "reviewer A vs reference" & hr$level == "domain" & hr$statistic == "exact", ]
  expect_equal(ka$estimate, 1)       # reviewer A copies the reference
  expect_true(all(c("reviewer A vs reviewer B", "claude vs reference (same studies)") %in% hr$comparison))
  expect_equal(unique(hr$n_studies), 6)
  expect_equal(unique(hr$arm[hr$comparison == "hydrogen vs reference (same studies)"]), "mid")
  # cross-tabulations cover every pair once
  expect_equal(sum(out$crosstabs$n), nrow(out$pairs))
  expect_true(file.exists(file.path(d, "results", "session_info.txt")))
  # end to end: the reported primary estimates equal irrCAC on the same pairs
  skip_if_not_installed("irrCAC")
  chk <- function(inst, lvl, w) {
    p <- out$pairs[out$pairs$instrument == inst & out$pairs$model_label == "claude" &
                   out$pairs$run_number == 1 & out$pairs$level == lvl, ]
    p <- p[!is.na(p$ref) & !is.na(p$mod) & p$ref != "No information" & p$mod != "No information", ]
    lv <- as.character(levels_for(inst, lvl))
    tb <- table(factor(p$ref, lv), factor(p$mod, lv))
    W <- if (w == "linear") irrCAC::linear.weights(seq_along(lv)) else irrCAC::identity.weights(seq_along(lv))
    got <- a[a$analysis == "primary" & a$instrument == inst & a$level == lvl & a$model == "claude" & a$run == 1, ]
    expect_equal(got$estimate[got$statistic == "kappa"], irrCAC::kappa2.table(tb, W)$coeff.val, tolerance = 1e-9, info = inst)
    expect_equal(got$estimate[got$statistic == "ac"], irrCAC::gwet.ac1.table(tb, W)$coeff.val, tolerance = 1e-9, info = inst)
    expect_equal(got$n_pairs[got$statistic == "kappa"], nrow(p), info = inst)
  }
  chk("rob2", "domain", "linear"); chk("robinsi", "domain", "linear"); chk("robinse", "domain", "linear")
  chk("probast", "domain", "identity"); chk("nos", "item_one", "identity")
})

test_that("Time and cost per study are read from the run log", {
  log <- data.frame(instrument = "rob2", study_id = c("A", "B", "B", "C"), model_label = "sol",
                    run_number = 1, status = c("ok", "network_error", "ok", "ok"),
                    duration_s = c(10, 5, 30, 20), input_tokens = c(100000, NA, 300000, 200000),
                    cache_read_tokens = 0, output_tokens = c(1000, NA, 2000, 1000))
  tc <- time_and_cost(log, file.path(root, "config", "models.yaml"))
  expect_equal(tc$studies_answered, 3); expect_equal(tc$failed_attempts, 1)
  expect_equal(tc$duration_s_median, 20)
  # 300K input is at or above Sol's 272K threshold, so it is billed at $4/$15
  expect_equal(tc$cost_usd_total, (100000 * 2 + 1000 * 10 + 300000 * 4 + 2000 * 15 + 200000 * 2 + 1000 * 10) / 1e6)
  expect_equal(tc$arm, "mid")
})

test_that("ROBINS-E algorithms follow the figures in the 2024 document", {
  A <- function(...) c(...)
  # Domain 1, variant (a)
  expect_equal(robinse_algorithm("D1", A("1.1" = "Y", "1.3" = "N", "1.2" = "PY", "1.4" = "N"), "a"),
               "Low (except for concerns about uncontrolled confounding)")
  expect_equal(robinse_algorithm("D1", A("1.1" = "Y", "1.3" = "N", "1.2" = "WN", "1.4" = "N"), "a"), "Some concerns")
  expect_equal(robinse_algorithm("D1", A("1.1" = "Y", "1.3" = "N", "1.2" = "Y", "1.4" = "PY"), "a"), "High")
  expect_equal(robinse_algorithm("D1", A("1.1" = "SN"), "a"), "High")
  expect_equal(robinse_algorithm("D1", A("1.1" = "WN", "1.3" = "N", "1.2" = "WN", "1.4" = "N"), "a"), "Some concerns")
  expect_equal(robinse_algorithm("D1", A("1.1" = "Y", "1.3" = "Y", "1.4" = "Y"), "a"), "Very high")
  expect_equal(robinse_algorithm("D1", A("1.1" = "Y", "1.3" = "Y", "1.4" = "N", "1.2" = "Y"), "a"), "High")
  expect_equal(robinse_algorithm("D1", A("1.1" = "Y", "1.3" = "Y", "1.4" = "N", "1.2" = "WN"), "a"), "Very high")
  # Domain 1, variant (b)
  expect_equal(robinse_algorithm("D1", A("1.1" = "Y", "1.2" = "Y", "1.3" = "Y", "1.5" = "N"), "b"),
               "Low (except for concerns about uncontrolled confounding)")
  expect_equal(robinse_algorithm("D1", A("1.1" = "Y", "1.2" = "WN", "1.3" = "WN", "1.5" = "N"), "b"), "Some concerns")
  expect_equal(robinse_algorithm("D1", A("1.1" = "N", "1.4" = "N", "1.5" = "N"), "b"), "High")
  expect_equal(robinse_algorithm("D1", A("1.1" = "NI", "1.4" = "Y"), "b"), "Very high")
  # Domain 2
  expect_equal(robinse_algorithm("D2", A("2.1" = "Y", "2.2" = "N")), "Low")
  expect_equal(robinse_algorithm("D2", A("2.1" = "Y", "2.2" = "WY", "2.3" = "N", "2.4" = "N")), "Low")
  expect_equal(robinse_algorithm("D2", A("2.1" = "Y", "2.2" = "SY", "2.3" = "N", "2.4" = "WY")), "High")
  expect_equal(robinse_algorithm("D2", A("2.1" = "WN", "2.2" = "N")), "Some concerns")
  expect_equal(robinse_algorithm("D2", A("2.1" = "SN", "2.2" = "SY")), "Very high")
  expect_equal(robinse_algorithm("D2", A("2.1" = "Y", "2.2" = "SY", "2.3" = "SY")), "Very high")
  # Domain 3
  expect_equal(robinse_algorithm("D3", A("3.1" = "Y", "3.3" = "N")), "Low")
  expect_equal(robinse_algorithm("D3", A("3.1" = "NI", "3.3" = "N")), "Some concerns")
  expect_equal(robinse_algorithm("D3", A("3.1" = "N", "3.2" = "N", "3.3" = "N", "3.6" = "N", "3.7" = "SN")), "Very high")
  expect_equal(robinse_algorithm("D3", A("3.1" = "Y", "3.3" = "Y", "3.4" = "Y", "3.5" = "Y", "3.6" = "PY")), "Some concerns")
  # Domain 4
  expect_equal(robinse_algorithm("D4", A("4.1" = "N")), "Low")
  expect_equal(robinse_algorithm("D4", A("4.1" = "Y", "4.2" = "NI")), "High")
  # Domain 5
  expect_equal(robinse_algorithm("D5", A("5.1" = "Y", "5.2" = "Y", "5.3" = "PY")), "Low")
  expect_equal(robinse_algorithm("D5", A("5.1" = "N", "5.2" = "Y", "5.3" = "Y", "5.4" = "Y", "5.5" = "N", "5.6" = "SY")), "Low")
  expect_equal(robinse_algorithm("D5", A("5.1" = "N", "5.2" = "Y", "5.3" = "Y", "5.4" = "Y", "5.5" = "SY", "5.10" = "N")), "Very high")
  expect_equal(robinse_algorithm("D5", A("5.1" = "N", "5.2" = "Y", "5.3" = "Y", "5.4" = "N", "5.7" = "Y", "5.8" = "Y")), "Some concerns")
  expect_equal(robinse_algorithm("D5", A("5.1" = "N", "5.2" = "Y", "5.3" = "Y", "5.4" = "N", "5.7" = "N", "5.9" = "WN", "5.10" = "N")), "High")
  # Domain 6
  expect_equal(robinse_algorithm("D6", A("6.1" = "N", "6.2" = "Y", "6.3" = "N")), "Low")
  expect_equal(robinse_algorithm("D6", A("6.1" = "NI", "6.2" = "Y", "6.3" = "N")), "Some concerns")
  expect_equal(robinse_algorithm("D6", A("6.1" = "PY")), "High")
  # Domain 7
  expect_equal(robinse_algorithm("D7", A("7.1" = "N", "7.2" = "N", "7.3" = "N", "7.4" = "PN", "7.5" = "N")), "Low")
  expect_equal(robinse_algorithm("D7", A("7.1" = "NI", "7.2" = "NI", "7.3" = "N", "7.4" = "PN", "7.5" = "N")), "Some concerns")
  expect_equal(robinse_algorithm("D7", A("7.1" = "N", "7.2" = "Y", "7.3" = "Y", "7.4" = "PN", "7.5" = "N")), "High")
  expect_equal(robinse_algorithm("D7", A("7.1" = "N", "7.2" = "Y", "7.3" = "Y", "7.4" = "PY", "7.5" = "N")), "Very high")
  # no branch for NI to 1.4
  expect_true(is.na(robinse_algorithm("D1", A("1.1" = "Y", "1.3" = "N", "1.2" = "Y", "1.4" = "NI"), "a")))
})

test_that("Sample-size projection runs and the equal-proportions table keeps kappa", {
  for (wt in c("identity", "linear", "quadratic")) {
    P <- 0.55 * diag(1 / 3, 3) + 0.45 / 9
    expect_equal(kappa_from_table(P, weight_matrix(3, wt)), 0.55)
  }
  d <- withr::local_tempdir()
  tabs <- simulate_benchmark(d, seed = 4)
  s <- ANALYSIS_SETTINGS; s$B <- 2
  out <- run_analysis(d, tabs, settings = s)
  ss <- SAMPLE_SIZE_SETTINGS; ss$reps <- 30; ss$grid <- c(10, 30, 100, 300)
  r <- sample_size_projection(out$pairs[out$pairs$instrument == "rob2", ], models = "claude", settings = ss)
  # 2 levels x 2 targets, or one note row for a level whose pilot kappa is not positive
  expect_true(nrow(r) %in% c(3, 4))
  expect_true(all(r$design_effect >= 1, na.rm = TRUE))
  if (!is.null(r$note)) expect_true(all(r$kappa[!is.na(r$note)] <= 0))
  expect_true(all(r$studies_observed[r$target_halfwidth == 0.10] >= r$studies_observed[r$target_halfwidth == 0.15], na.rm = TRUE))
})
