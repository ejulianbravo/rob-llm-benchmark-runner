# Human-reference agreement on the review sample (secondary outcome; Elena
# Dragioti's suggestion, decision log D174).
#
# Two reviewers each re-assess the review-sample studies (samples.R) without
# seeing the reference or any model rating. Each reviewer's own ratings,
# before consensus, are compared with the published reference using the same
# statistics, weights and levels as the models. The two reviewers are also
# compared with each other. Each model's run-1 agreement with the reference on
# the same studies is reported alongside. All results are descriptive: with 6
# studies per instrument the intervals are wide.
#
# reviewer_tables: a list by instrument; each a data frame with study_id,
#   reviewer (e.g. "A", "B") and the same rating columns as the reference table
#   (d1, d2, ..., overall; NOS: s1_stars, ..., oe3_stars; PROBAST: d1_rob, ...,
#   overall_rob, d1_app, ..., overall_app).
# pairs: run_analysis()$pairs (model ratings), for the models on the same studies.

human_reference_agreement <- function(dataset_dir, reviewer_tables, pairs = NULL,
                                      settings = ANALYSIS_SETTINGS) {
  B <- settings$B; seed <- settings$seed
  R <- list(); add <- function(x) R[[length(R) + 1]] <<- x
  for (inst in intersect(names(SCALES), names(reviewer_tables))) {
    rv <- reviewer_tables[[inst]]
    rv$model_label <- paste("reviewer", rv$reviewer); rv$run_number <- 1
    ref <- load_reference(dataset_dir, inst)
    st <- load_study_table(dataset_dir, inst)
    st <- st[st$study_id %in% rv$study_id, ]
    reviewers <- sort(unique(rv$model_label))
    P <- build_pairs(inst, ref, st, rv, reviewers, 1)
    levels_inst <- if (inst == "nos") c("item_one", "item_c") else c("domain", "overall")
    for (lvl in levels_inst) {
      for (r in reviewers) {
        add(agree(P[P$model_label == r & P$level == lvl, ], inst, lvl, B, seed,
                  comparison = paste(r, "vs reference"), n_studies = nrow(st)))
      }
      if (length(reviewers) >= 2) {
        a <- P[P$model_label == reviewers[1] & P$level == lvl, ]
        b <- P[P$model_label == reviewers[2] & P$level == lvl, ]
        b <- b[match(paste(a$study_id, a$unit), paste(b$study_id, b$unit)), ]
        rr <- a; rr$ref <- a$mod; rr$mod <- b$mod
        add(agree(rr, inst, lvl, B, seed, comparison = paste(reviewers[1], "vs", reviewers[2]),
                  n_studies = nrow(st)))
      }
      if (!is.null(pairs)) for (m in settings$models) {
        pm <- pairs[pairs$instrument == inst & pairs$model_label == m & pairs$run_number == 1 &
                    pairs$level == lvl & pairs$study_id %in% st$study_id, ]
        if (nrow(pm)) add(agree(pm, inst, lvl, B, seed, comparison = paste(m, "vs reference (same studies)"),
                                n_studies = nrow(st)))
      }
    }
  }
  out <- bind_fill(R)
  if (!is.null(out)) {
    m <- sub(" vs reference \\(same studies\\)$", "", out$comparison)
    out$arm <- unname(settings$arm[m])
  }
  out
}
