# Agreement coefficients for two raters (model and reference) and the cluster
# bootstrap used for all confidence intervals.
#
# The coefficient formulas below are the standard ones for a two-rater
# contingency table (Cohen's kappa, Gwet's AC1/AC2, Brennan-Prediger) and give
# the same values as irrCAC 1.4 (kappa2.table, gwet.ac1.table, bp2.table); the
# tests check this. They are written out here so the bootstrap (5,000
# replicates, many analyses) runs in reasonable time.
#
# Brennan-Prediger with identity weights is the multi-category form of PABAK;
# with two categories it equals PABAK.

weight_matrix <- function(k, type = c("identity", "linear", "quadratic")) {
  type <- match.arg(type)
  i <- matrix(seq_len(k), k, k); j <- t(i)
  if (type == "identity" || k == 1) return((i == j) * 1)
  if (type == "linear") return(1 - abs(i - j) / (k - 1))
  1 - ((i - j) / (k - 1))^2
}

# r, m: vectors of category names (same scale); levels: the scale, in order.
# Pairs with a missing value on either side are dropped (complete case).
coefficients_2r <- function(r, m, levels, weights = "identity") {
  keep <- !is.na(r) & !is.na(m)
  r <- factor(r[keep], levels = levels); m <- factor(m[keep], levels = levels)
  n <- length(r); k <- length(levels)
  na_out <- c(n = n, exact = NA, kappa = NA, ac = NA, bp = NA)
  if (n == 0) return(na_out)
  p <- table(r, m) / n
  w <- weight_matrix(k, weights)
  pa <- sum(w * p)
  pr <- rowSums(p); pm <- colSums(p)
  pe_k <- sum(w * outer(pr, pm))
  kappa <- if (isTRUE(all.equal(pe_k, 1))) NA else (pa - pe_k) / (1 - pe_k)
  pik <- (pr + pm) / 2
  tw <- sum(w)
  pe_g <- if (k > 1) tw / (k * (k - 1)) * sum(pik * (1 - pik)) else NA
  ac <- if (is.na(pe_g) || isTRUE(all.equal(pe_g, 1))) NA else (pa - pe_g) / (1 - pe_g)
  pe_b <- tw / k^2
  bp <- if (isTRUE(all.equal(pe_b, 1))) NA else (pa - pe_b) / (1 - pe_b)
  c(n = n, exact = mean(as.character(r) == as.character(m)), kappa = kappa, ac = ac, bp = bp)
}

# Cluster bootstrap: resample source reviews with replacement, then studies
# within each sampled source with replacement; every row (domain or item) of a
# sampled study comes with it. `stat` is a function of a data frame returning a
# named numeric vector. Returns the estimate and percentile 95% CIs.
#
# For analyses that span instruments (pooled summaries), `strata` names a
# column: sources are resampled within each stratum.
cluster_boot <- function(data, stat, B = 5000, seed = 20261115,
                         source_col = "source_id", study_col = "study_id", strata = NULL) {
  est <- stat(data)
  if (B <= 0 || nrow(data) == 0) {
    return(data.frame(statistic = names(est), estimate = unname(est), ci_low = NA, ci_high = NA))
  }
  set.seed(seed)
  by_study <- split(seq_len(nrow(data)), data[[study_col]])
  src_of <- tapply(data[[source_col]], data[[study_col]], `[`, 1)
  studies_by_src <- split(names(src_of), src_of)
  srcs_by_stratum <- if (is.null(strata)) list(all = names(studies_by_src)) else {
    st <- tapply(data[[strata]], data[[source_col]], `[`, 1)
    split(names(st), st)
  }
  reps <- matrix(NA_real_, B, length(est), dimnames = list(NULL, names(est)))
  for (b in seq_len(B)) {
    idx <- integer(0)
    for (srcs in srcs_by_stratum) {
      pick <- srcs[sample.int(length(srcs), length(srcs), replace = TRUE)]
      for (s in pick) {
        st <- studies_by_src[[s]]
        st <- st[sample.int(length(st), length(st), replace = TRUE)]
        idx <- c(idx, unlist(by_study[st], use.names = FALSE))
      }
    }
    reps[b, ] <- stat(data[idx, , drop = FALSE])
  }
  ci <- apply(reps, 2, stats::quantile, probs = c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  data.frame(statistic = names(est), estimate = unname(est),
             ci_low = ci[1, ], ci_high = ci[2, ],
             boot_na = colSums(is.na(reps)), row.names = NULL)
}

# Agreement statistics for one set of pairs (columns ref, mod), with CIs.
agreement_stats <- function(pairs, levels, weights, B, seed, strata = NULL) {
  stat <- function(d) {
    x <- coefficients_2r(d$ref, d$mod, levels, weights)
    x[c("kappa", "ac", "bp", "exact")]
  }
  res <- cluster_boot(pairs, stat, B = B, seed = seed, strata = strata)
  cc <- !is.na(pairs$ref) & !is.na(pairs$mod)
  res$n_pairs <- sum(cc)
  res$n_studies <- length(unique(pairs$study_id[cc]))
  res$n_sources <- length(unique(pairs$source_id[cc]))
  res
}

# Sensitivity and specificity of "high" (model) against "high" (reference).
sens_spec_stats <- function(pairs, B, seed) {
  stat <- function(d) {
    cc <- !is.na(d$ref_high) & !is.na(d$mod_high)
    r <- d$ref_high[cc]; m <- d$mod_high[cc]
    c(sensitivity = if (sum(r)) mean(m[r]) else NA,
      specificity = if (sum(!r)) mean(!m[!r]) else NA)
  }
  res <- cluster_boot(pairs, stat, B = B, seed = seed)
  cc <- !is.na(pairs$ref_high) & !is.na(pairs$mod_high)
  res$n_pairs <- sum(cc); res$n_ref_high <- sum(pairs$ref_high[cc])
  res
}

# Intraclass correlation, two-way, absolute agreement, single rater: ICC(A,1)
# (McGraw and Wong 1996), for NOS total stars.
icc_a1 <- function(x, y) {
  cc <- !is.na(x) & !is.na(y); x <- x[cc]; y <- y[cc]
  n <- length(x); if (n < 3) return(NA)
  m <- cbind(x, y); k <- 2
  gm <- mean(m)
  msr <- k * sum((rowMeans(m) - gm)^2) / (n - 1)
  msc <- n * sum((colMeans(m) - gm)^2) / (k - 1)
  sse <- sum((m - outer(rowMeans(m), rep(1, k)) - outer(rep(1, n), colMeans(m)) + gm)^2)
  mse <- sse / ((n - 1) * (k - 1))
  (msr - mse) / (msr + (k - 1) * mse + k / n * (msc - mse))
}
