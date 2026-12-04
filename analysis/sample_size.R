# Sample-size projection for a future, larger benchmark (protocol: Statistical
# analysis, "Sample-size projection"; decision log D127 item 1).
#
# Question: how many studies per instrument would a future dataset need for
# the 95% CI of the weighted kappa to have a half-width of 0.10 or 0.15?
# Done for each instrument, model and level (domain, overall), run 1, under two
# scenarios:
#   observed  the pilot's joint distribution of (reference, model) ratings,
#             so the true kappa is the pilot kappa and the category
#             proportions are the pilot's;
#   equal     equal category proportions with the same kappa: the table
#             P = kappa * diag(1/k) + (1 - kappa) / k^2, whose weighted kappa
#             (any weights) equals kappa.
#
# Clustering (domains within studies, studies within reviews) is kept:
#   observed  each simulated dataset of N studies is drawn by resampling whole
#             source reviews, then whole studies within them, from the pilot
#             pairs, until N studies are reached;
#   equal     pairs are drawn independently from the table and the variance is
#             inflated by the design effect measured in the observed scenario
#             at the pilot size (clustered variance / independent variance).
# The half-width is half the distance between the 2.5% and 97.5% quantiles of
# kappa over the simulated datasets. N is the smallest value on a grid that
# reaches the target (the smallest grid value is 10 studies).
#
# Check: closed-form sizes for unweighted kappa that ignore clustering
# (Rotondi & Donner 2012; kappaSize package, 2 to 5 categories), converted
# from pairs to studies by dividing by the number of domains per study.
#
# This is a planning result for a future study, not a test, and depends on the
# pilot estimate being the true kappa. The equal scenario assumes clustering
# widens the interval by the same factor as with the pilot's proportions
# (method kept as is, Edward, D164).

SAMPLE_SIZE_SETTINGS <- list(targets = c(0.10, 0.15), reps = 1000, seed = 20261115,
                             grid = c(10, 20, 30, 50, 75, 100, 150, 200, 300, 400, 600, 800, 1000, 1500, 2000))

kappa_from_table <- function(P, w) {
  P <- P / sum(P)
  pe <- sum(w * outer(rowSums(P), colSums(P)))
  (sum(w * P) - pe) / (1 - pe)
}

# Draw one dataset of about N studies by resampling sources, then studies.
draw_clustered <- function(pairs, N) {
  by_study <- split(seq_len(nrow(pairs)), pairs$study_id)
  src <- tapply(pairs$source_id, pairs$study_id, `[`, 1)
  st_by_src <- split(names(src), src)
  idx <- integer(0); n <- 0
  while (n < N) {
    s <- st_by_src[[sample.int(length(st_by_src), 1)]]
    take <- s[sample.int(length(s), length(s), replace = TRUE)]
    take <- take[seq_len(min(length(take), N - n))]
    idx <- c(idx, unlist(by_study[take], use.names = FALSE)); n <- n + length(take)
  }
  pairs[idx, ]
}

halfwidth <- function(k) unname(diff(stats::quantile(k, c(0.025, 0.975), na.rm = TRUE)) / 2)

project_one <- function(pairs, levels, weights, settings = SAMPLE_SIZE_SETTINGS) {
  pairs <- pairs[!is.na(pairs$ref) & !is.na(pairs$mod), ]
  if (nrow(pairs) < 10) return(NULL)
  k <- length(levels); w <- weight_matrix(k, weights)
  units_per_study <- nrow(pairs) / length(unique(pairs$study_id))
  P_obs <- table(factor(pairs$ref, levels), factor(pairs$mod, levels))
  kap <- kappa_from_table(P_obs, w)
  if (!is.finite(kap) || kap <= 0) return(data.frame(note = "pilot kappa not positive; no projection", kappa = kap))
  set.seed(settings$seed)
  kfun <- function(d) coefficients_2r(d$ref, d$mod, levels, weights)[["kappa"]]
  # observed scenario: clustered resampling
  hw_obs <- vapply(settings$grid, function(N) halfwidth(replicate(settings$reps, kfun(draw_clustered(pairs, N)))), 0)
  # design effect at the pilot size
  n_pilot <- length(unique(pairs$study_id))
  v_clu <- stats::var(replicate(settings$reps, kfun(draw_clustered(pairs, n_pilot))), na.rm = TRUE)
  iid_kappa <- function(P, n) replicate(settings$reps, {
    x <- stats::rmultinom(1, n, as.vector(P / sum(P)))
    kappa_from_table(matrix(x, k, k), w)
  })
  v_iid <- stats::var(iid_kappa(P_obs, nrow(pairs)), na.rm = TRUE)
  deff <- max(1, v_clu / v_iid)
  # equal scenario: independent pairs, variance inflated by the design effect
  P_eq <- kap * diag(1 / k, k) + (1 - kap) / k^2
  hw_eq <- vapply(settings$grid, function(N) {
    kk <- iid_kappa(P_eq, round(N * units_per_study))
    stats::qnorm(0.975) * stats::sd(kk, na.rm = TRUE) * sqrt(deff)
  }, 0)
  first_n <- function(hw, t) { i <- which(hw <= t); if (length(i)) settings$grid[min(i)] else NA }
  # closed-form check: unweighted kappa, no clustering (kappaSize, 2-5 categories)
  cf <- function(t, props) {
    if (!requireNamespace("kappaSize", quietly = TRUE) || k < 2 || k > 5) return(NA)
    k0 <- coefficients_2r(pairs$ref, pairs$mod, levels, "identity")[["kappa"]]
    if (!is.finite(k0) || k0 <= 0) return(NA)
    fn <- switch(as.character(k), "2" = kappaSize::CIBinary, "3" = kappaSize::CI3Cats,
                 "4" = kappaSize::CI4Cats, "5" = kappaSize::CI5Cats)
    pr <- if (k == 2) props[2] else props
    n <- tryCatch(fn(kappa0 = k0, kappaL = max(k0 - t, 0.001), kappaU = min(k0 + t, 0.999), props = pr)$n,
                  error = function(e) NA)
    ceiling(n / units_per_study)
  }
  props_obs <- as.vector(rowSums(P_obs) / sum(P_obs))
  props_obs[props_obs == 0] <- 1e-3; props_obs <- props_obs / sum(props_obs)
  do.call(rbind, lapply(settings$targets, function(t) data.frame(
    pilot_kappa = kap, weights = weights, units_per_study = units_per_study, design_effect = deff,
    target_halfwidth = t,
    studies_observed = first_n(hw_obs, t), studies_equal = first_n(hw_eq, t),
    studies_closed_form_observed = cf(t, props_obs), studies_closed_form_equal = cf(t, rep(1 / k, k)))))
}

# All instruments, models and levels, run 1. `pairs` is run_analysis()$pairs.
sample_size_projection <- function(pairs, models = ANALYSIS_SETTINGS$models, settings = SAMPLE_SIZE_SETTINGS) {
  out <- list()
  for (inst in unique(pairs$instrument)) for (m in models) {
    lv_set <- if (inst == "nos") c("item_one", "item_c") else c("domain", "overall")
    for (lvl in lv_set) {
      p <- pairs[pairs$instrument == inst & pairs$model_label == m & pairs$run_number == 1 & pairs$level == lvl, ]
      p <- drop_no_info(p)
      lv <- levels_for(inst, lvl)
      if (inst == "nos") { p$ref <- as.numeric(p$ref); p$mod <- as.numeric(p$mod) }
      r <- project_one(p, lv, weights_for(inst, lvl), settings)
      if (!is.null(r)) out[[length(out) + 1]] <- cbind(instrument = inst, model = m, level = lvl, r)
    }
  }
  bind_fill(out)
}
