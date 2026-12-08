# Rules that derive judgements from other judgements or answers.
#
# 1. Overall from domains: the same rules used for the reference's
#    overall_calculated in the frozen dataset (dataset scripts 43, 22, 32, 11):
#    RoB 2      all Low -> Low; any High -> High; otherwise Some concerns.
#    ROBINS-I   any Critical -> Critical; else any Serious -> Serious; else, if
#               any domain is No information -> left missing (the tool's rule
#               needs judgement, dataset D049); else Moderate if any Moderate,
#               else Low.
#    ROBINS-E   the most severe domain judgement.
#    PROBAST    any High -> High; all Low -> Low; otherwise Unclear (risk of
#               bias and applicability alike).
#    Any missing domain -> overall left missing.
#
# 2. RoB 2 domain judgements from the signalling answers, following the
#    algorithms in the RoB 2 guidance and cribsheet (22 August 2019),
#    individually randomised parallel-group trials. Domain 2 uses the
#    assignment or adherence version according to the effect of interest the
#    model used. "Yes" means Y or PY, "No" means N or PN, NI is kept apart.
#    Checked by Claude against the cribsheet figures (pp. 6, 10, 13, 16, 19,
#    23) on 4 December 2026, and by Edward on 7 December 2026 (all paths
#    listed by algorithm_paths.R match the figures; decision log D169).
#
# 3. ROBINS-E domain judgements from the signalling answers, following the
#    algorithm figures in the ROBINS-E full version (24 March 2024): Domain 1
#    variant (a) p. 25 and variant (b) p. 28; Domain 2 p. 35 (same for all
#    variants); Domain 3 p. 43; Domain 4 p. 46; Domain 5 p. 52; Domain 6 p. 55;
#    Domain 7 p. 62. Answers: Y, PY, PN, N, NI, and the strong/weak forms
#    SY, WY, WN, SN where the tool uses them.
#    Where a figure has no branch for an answer (for example NI to 1.4, 1.5,
#    3.7 or 5.10), the result is NA. One gap is filled: in Domain 1 variant
#    (a), the lower 1.3 box (after WN to 1.1) shows only N/PN and Y/PY; NI is
#    treated like N/PN, as in the upper 1.3 box (Edward, D164).
#    Domain 1 returns "Low (except for concerns about uncontrolled
#    confounding)" where the figure does; scales.R counts it as Low.
#    Checked by Edward against the figures on 7 December 2026: all paths
#    listed by algorithm_paths.R match (decision log D169).

overall_from_domains <- function(d, instrument) {
  if (any(is.na(d))) return(NA_character_)
  switch(instrument,
    rob2 = if (all(d == "Low")) "Low" else if (any(d == "High")) "High" else "Some concerns",
    robinsi = {
      if (any(d == "Critical")) "Critical" else if (any(d == "Serious")) "Serious"
      else if (any(d == "No information")) NA_character_
      else if (any(d == "Moderate")) "Moderate" else "Low"
    },
    robinse = SCALES$robinse$levels[max(match(d, SCALES$robinse$levels))],
    probast = if (any(d == "High")) "High" else if (all(d == "Low")) "Low" else "Unclear",
    stop("No overall rule for ", instrument))
}

yes <- function(a) !is.na(a) & a %in% c("Y", "PY")
no  <- function(a) !is.na(a) & a %in% c("N", "PN")
ni  <- function(a) !is.na(a) & a == "NI"

# a: named character vector of answers for one domain, names like "1.1".
# Returns "Low", "Some concerns", "High", or NA when an answer the algorithm
# needs is missing.
rob2_algorithm <- function(domain, a, effect = "assignment") {
  g <- function(q) { v <- a[q]; if (is.null(v) || length(v) == 0) NA_character_ else unname(v) }
  need <- function(...) { v <- c(...); !any(is.na(v) | v %in% c("", "NA")) }
  switch(domain,
    D1 = {
      q2 <- g("1.2"); if (!need(q2)) return(NA)
      if (no(q2)) return("High")
      q3 <- g("1.3"); if (!need(q3)) return(NA)
      if (ni(q2)) return(if (yes(q3)) "High" else "Some concerns")
      q1 <- g("1.1"); if (!need(q1)) return(NA)
      if (no(q1)) return("Some concerns")
      if (yes(q3)) "Some concerns" else "Low"
    },
    D2 = if (identical(effect, "adherence")) {
      # 2.4 and 2.5 may be NA (not applicable): NA counts like N/PN (cribsheet: "Both NA/N/PN");
      # 2.3 NA counts like Y/PY ("NA/Y/PY").
      q <- g   # answers read only where the algorithm uses them
      present <- function(v) !is.na(v) && nzchar(v)
      if (!present(q("2.1")) || !present(q("2.2"))) return(NA)
      aware <- !(no(q("2.1")) && no(q("2.2")))
      if (aware && !present(q("2.3"))) return(NA)
      ok23 <- yes(q("2.3")) || identical(unname(q("2.3")), "NA")
      ok45 <- function(v) no(v) || identical(unname(v), "NA")
      if (!(aware && !ok23)) {          # 2.3 fine (or not asked): 2.4 and 2.5 decide
        if (!present(q("2.4")) || !present(q("2.5"))) return(NA)
      }
      problem <- (aware && !ok23) || (present(q("2.4")) && !ok45(q("2.4"))) || (present(q("2.5")) && !ok45(q("2.5")))
      if (!problem) return("Low")
      if (!need(q("2.6"))) return(NA)
      if (yes(q("2.6"))) "Some concerns" else "High"
    } else {
      q <- g
      if (!need(q("2.1"), q("2.2"), q("2.6"))) return(NA)
      # Part 1: effect of assignment, deviations from intended interventions
      p1 <- if (no(q("2.1")) && no(q("2.2"))) "Low" else {
        if (!need(q("2.3"))) return(NA)
        if (no(q("2.3"))) "Low" else if (ni(q("2.3"))) "Some concerns" else {
          if (!need(q("2.4"))) return(NA)
          if (no(q("2.4"))) "Some concerns" else {
            if (!need(q("2.5"))) return(NA)
            if (yes(q("2.5"))) "Some concerns" else "High"
          }
        }
      }
      # Part 2: appropriateness of the analysis
      p2 <- if (yes(q("2.6"))) "Low" else {
        if (!need(q("2.7"))) return(NA)
        if (no(q("2.7"))) "Some concerns" else "High"
      }
      if (p1 == "High" || p2 == "High") "High" else if (p1 == "Low" && p2 == "Low") "Low" else "Some concerns"
    },
    D3 = {
      q1 <- g("3.1"); if (!need(q1)) return(NA)
      if (yes(q1)) return("Low")
      q2 <- g("3.2"); if (!need(q2)) return(NA)
      if (yes(q2)) return("Low")
      q3 <- g("3.3"); if (!need(q3)) return(NA)
      if (no(q3)) return("Low")
      q4 <- g("3.4"); if (!need(q4)) return(NA)
      if (no(q4)) "Some concerns" else "High"
    },
    D4 = {
      q1 <- g("4.1"); q2 <- g("4.2"); if (!need(q1, q2)) return(NA)
      if (yes(q1) || yes(q2)) return("High")
      start_low <- no(q2)                 # 4.2 N/PN: path can end Low; 4.2 NI: at best Some concerns
      q3 <- g("4.3"); if (!need(q3)) return(NA)
      if (no(q3)) return(if (start_low) "Low" else "Some concerns")
      q4 <- g("4.4"); if (!need(q4)) return(NA)
      if (no(q4)) return(if (start_low) "Low" else "Some concerns")
      q5 <- g("4.5"); if (!need(q5)) return(NA)
      if (no(q5)) "Some concerns" else "High"
    },
    D5 = {
      q1 <- g("5.1"); q2 <- g("5.2"); q3 <- g("5.3")
      if (!need(q1, q2, q3)) return(NA)
      if (yes(q2) || yes(q3)) return("High")
      if (yes(q1) && no(q2) && no(q3)) "Low" else "Some concerns"
    },
    NA_character_)
}


# ---- ROBINS-E -------------------------------------------------------------

robinse_algorithm <- function(domain, a, variant = NULL) {
  g <- function(q) { v <- a[q]; if (is.null(v) || length(v) == 0) NA_character_ else toupper(trimws(unname(v))) }
  is <- function(v, set) !is.na(v) && v %in% set
  LOWX <- "Low (except for concerns about uncontrolled confounding)"
  SC <- "Some concerns"; HI <- "High"; VH <- "Very high"
  YES <- c("Y", "PY"); NO <- c("N", "PN")
  switch(domain,
    D1 = if (identical(variant, "b")) {
      q11 <- g("1.1")
      if (is(q11, c(NO, "NI"))) {
        q14 <- g("1.4")
        if (is(q14, YES)) return(VH)
        if (!is(q14, c(NO, "NI"))) return(NA)
        q15 <- g("1.5"); if (is(q15, YES)) return(VH); if (is(q15, NO)) return(HI); return(NA)
      }
      if (!is(q11, YES)) return(NA)
      q12 <- g("1.2")
      if (is(q12, c("SN", "NI"))) return(HI)
      q13 <- g("1.3")
      neg <- function(ok) { q15 <- g("1.5"); if (is(q15, NO)) ok else if (is(q15, YES)) HI else NA }
      if (is(q12, YES)) {
        if (is(q13, c("SN", "NI"))) return(HI)
        if (is(q13, YES)) return(neg(LOWX))
        if (is(q13, "WN")) return(neg(SC))
        return(NA)
      }
      if (is(q12, "WN")) {
        if (is(q13, c("SN", "NI"))) return(HI)
        if (is(q13, c(YES, "WN"))) return(neg(SC))
        return(NA)
      }
      NA
    } else {
      q11 <- g("1.1")
      if (is(q11, c("SN", "NI"))) return(HI)
      neg <- function(ok) { q14 <- g("1.4"); if (is(q14, NO)) ok else if (is(q14, YES)) HI else NA }
      post <- function() {                       # controlled for post-exposure variables
        q14 <- g("1.4")
        if (is(q14, YES)) return(VH)
        if (!is(q14, NO)) return(NA)
        q12 <- g("1.2")
        if (is(q12, YES)) HI else if (is(q12, c("SN", "WN", "NI"))) VH else NA
      }
      if (is(q11, YES) || is(q11, "WN")) { q13 <- g("1.3"); q12 <- if (!is(q13, YES)) g("1.2") else NA }
      if (is(q11, YES)) {
        if (is(q13, YES)) return(post())
        if (!is(q13, c(NO, "NI"))) return(NA)
        if (is(q12, YES)) return(neg(LOWX))
        if (is(q12, "WN")) return(neg(SC))
        if (is(q12, c("SN", "NI"))) return(HI)
        return(NA)
      }
      if (is(q11, "WN")) {
        if (is(q13, YES)) return(post())
        if (!is(q13, c(NO, "NI"))) return(NA)
        if (is(q12, c(YES, "WN"))) return(neg(SC))
        if (is(q12, c("SN", "NI"))) return(HI)
        return(NA)
      }
      NA
    },
    D2 = {
      q21 <- g("2.1"); q22 <- g("2.2"); q23 <- g("2.3"); q24 <- g("2.4")
      box <- function() {                         # bias from mismeasurement of the exposure
        if (is(q23, "SY")) return("High")
        if (is(q23, NO)) { if (is(q24, NO)) return("Low"); if (is(q24, c("WY", "NI"))) return("Some");
                           if (is(q24, "SY")) return("High"); return(NA) }
        if (is(q23, c("WY", "NI"))) { if (is(q24, "SY")) return("High"); if (is(q24, c(NO, "WY", "NI"))) return("Some"); return(NA) }
        NA
      }
      row <- if (is(q21, YES)) 1 else if (is(q21, c("WN", "NI"))) 2 else if (is(q21, "SN")) 3 else return(NA)
      if (is(q22, NO)) return(c("Low", SC, HI)[row])
      if (row == 3 && is(q22, "SY")) return(VH)
      b <- box(); if (is.na(b)) return(NA)
      if (is(q22, c("WY", "NI"))) return(switch(row,
        c(Low = "Low", Some = SC, High = HI)[[b]],
        c(Low = SC, Some = HI, High = HI)[[b]],
        c(Low = HI, Some = VH, High = VH)[[b]]))
      if (is(q22, "SY")) return(switch(row,
        c(Low = SC, Some = HI, High = VH)[[b]],
        c(Low = HI, Some = VH, High = VH)[[b]]))
      NA
    },
    D3 = {
      q <- g
      A <- if (is(q("3.1"), YES)) "Low" else if (is(q("3.1"), "NI")) "Some" else if (is(q("3.1"), NO)) {
        if (is(q("3.2"), c(YES, "NI"))) "Some" else if (is(q("3.2"), NO)) "High" else NA } else NA
      B <- if (is(q("3.3"), NO)) "Low" else if (is(q("3.3"), "NI")) "Some" else if (is(q("3.3"), YES)) {
        if (is(q("3.4"), NO)) "Low" else if (is(q("3.4"), "NI")) "Some" else if (is(q("3.4"), YES)) {
          if (is(q("3.5"), c(NO, "NI"))) "Some" else if (is(q("3.5"), YES)) "High" else NA } else NA } else NA
      if (is.na(A) || is.na(B)) return(NA)
      if (A == "Low" && B == "Low") return("Low")
      if (A != "High" && B != "High") return(SC)
      if (is(q("3.6"), YES)) return(SC)
      if (!is(q("3.6"), c(NO, "NI"))) return(NA)
      if (is(q("3.7"), YES)) SC else if (is(q("3.7"), "WN")) HI else if (is(q("3.7"), "SN")) VH else NA
    },
    D4 = {
      q1 <- g("4.1"); q2 <- g("4.2")
      if (is(q1, NO)) "Low" else if (is(q1, "NI")) SC else if (is(q1, YES)) {
        if (is(q2, YES)) SC else if (is(q2, c(NO, "NI"))) HI else NA } else NA
    },
    D5 = {
      q <- g
      q13 <- c(q("5.1"), q("5.2"), q("5.3"))
      if (all(vapply(q13, is, TRUE, YES))) return("Low")
      if (!all(vapply(q13, is, TRUE, c(YES, NO, "NI")))) return(NA)
      ev <- function(bad) if (is(q("5.10"), YES)) SC else if (is(q("5.10"), NO)) bad else NA
      if (is(q("5.4"), c(YES, "NI"))) {
        if (is(q("5.5"), NO)) return(if (is(q("5.6"), "SY")) "Low" else if (is(q("5.6"), c("WY", "NI"))) SC
                                     else if (is(q("5.6"), NO)) HI else NA)
        if (is(q("5.5"), c("WY", "NI"))) return(ev(HI))
        if (is(q("5.5"), "SY")) return(ev(VH))
        return(NA)
      }
      if (!is(q("5.4"), NO)) return(NA)
      m <- if (is(q("5.7"), YES)) q("5.8") else if (is(q("5.7"), NO)) q("5.9") else return(NA)
      if (is(m, YES)) SC else if (is(m, c("WN", "NI"))) ev(HI) else if (is(m, "SN")) ev(VH) else NA
    },
    D6 = {
      q1 <- g("6.1"); q2 <- g("6.2"); q3 <- g("6.3")
      if (is(q1, YES)) return(HI)
      if (is(q1, NO)) {
        if (is(q2, NO)) return("Low")
        if (!is(q2, c(YES, "NI"))) return(NA)
        return(if (is(q3, NO)) "Low" else if (is(q3, c("WY", "NI"))) SC else if (is(q3, "SY")) HI else NA)
      }
      if (is(q1, "NI")) {
        if (is(q2, NO)) return(SC)
        if (!is(q2, c(YES, "NI"))) return(NA)
        return(if (is(q3, c("WY", NO, "NI"))) SC else if (is(q3, "SY")) HI else NA)
      }
      NA
    },
    D7 = {
      q1 <- g("7.1")
      if (is(q1, YES)) return("Low")
      if (!is(q1, c(NO, "NI"))) return(NA)
      r <- vapply(paste0("7.", 2:5), g, "")
      if (any(is.na(r) | !r %in% c(YES, NO, "NI"))) return(NA)
      ny <- sum(r %in% YES)
      if (ny > 2) VH else if (ny >= 1) HI else if (any(r == "NI")) SC else "Low"
    },
    NA_character_)
}
