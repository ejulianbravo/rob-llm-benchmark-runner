# Two random samples of benchmark studies, drawn before any benchmark run
# (decision log D174, D175), so that neither depends on the model outputs.
#
#   review:     6 studies per instrument for the human review. Two reviewers
#               re-assess each study blind (no reference or model rating seen).
#               Their ratings give human-reference agreement on the same
#               studies as the models (secondary outcome). Afterwards they
#               classify the disagreements between models and reference in
#               these studies.
#   extraction: 6 other studies per instrument for an independent second
#               extraction of the reference ratings from the source reviews,
#               by hand and without AI.
#
# Procedure: instruments in the fixed order rob2, robinsi, robinse, nos,
# probast; within each, the study IDs sorted; set.seed(20261115) once, then
# for each instrument sample() draws 12 studies in random order: the first 6
# form the review sample and the next 6 the extraction sample. The two samples
# do not overlap, so whoever does the extraction can still be a blinded
# reviewer of the review sample. R's sample() uses the "Rejection" method
# (default since R 3.6.0), so the draw is the same in any later R version.

SAMPLE_ORDER <- c("rob2", "robinsi", "robinse", "nos", "probast")

draw_samples <- function(dataset_dir, n_per_instrument = 6, seed = 20261115) {
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  out <- lapply(SAMPLE_ORDER, function(inst) {
    ids <- sort(load_study_table(dataset_dir, inst)$study_id)
    pick <- ids[sample.int(length(ids), 2 * n_per_instrument)]
    data.frame(instrument = inst, study_id = pick,
               sample = rep(c("review", "extraction"), each = n_per_instrument),
               draw_order = seq_along(pick), stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}
