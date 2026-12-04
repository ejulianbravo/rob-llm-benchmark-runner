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
#    TO CHECK before freezing: these were written from the published
#    algorithms; a second person should check them against the cribsheet
#    figures.
#
# 3. ROBINS-E domain judgements from the signalling answers: NOT YET WRITTEN.
#    The ROBINS-E algorithms are figures in the 24 March 2024 document and
#    need to be read from it.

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
      q1 <- g("1.1"); q2 <- g("1.2"); q3 <- g("1.3")
      if (!need(q2, q3)) return(NA)
      if (no(q2)) return("High")
      if (ni(q2)) return(if (yes(q3)) "High" else "Some concerns")
      if (!need(q1)) return(NA)
      if (no(q1)) return("Some concerns")
      if (yes(q3)) "Some concerns" else "Low"
    },
    D2 = if (identical(effect, "adherence")) {
      q <- vapply(c("2.1", "2.2", "2.3", "2.4", "2.5", "2.6"), g, "")
      if (!need(q["2.1"], q["2.2"], q["2.4"], q["2.5"])) return(NA)
      aware <- !(no(q["2.1"]) && no(q["2.2"]))
      if (aware && !need(q["2.3"])) return(NA)
      problem <- (aware && !yes(q["2.3"])) || !no(q["2.4"]) || !no(q["2.5"])
      if (!problem) return("Low")
      if (!need(q["2.6"])) return(NA)
      if (yes(q["2.6"])) "Some concerns" else "High"
    } else {
      q <- vapply(c("2.1", "2.2", "2.3", "2.4", "2.5", "2.6", "2.7"), g, "")
      if (!need(q["2.1"], q["2.2"], q["2.6"])) return(NA)
      # Part 1: effect of assignment, deviations from intended interventions
      p1 <- if (no(q["2.1"]) && no(q["2.2"])) "Low" else {
        if (!need(q["2.3"])) return(NA)
        if (no(q["2.3"])) "Low" else if (ni(q["2.3"])) "Some concerns" else {
          if (!need(q["2.4"])) return(NA)
          if (no(q["2.4"])) "Some concerns" else {
            if (!need(q["2.5"])) return(NA)
            if (yes(q["2.5"])) "Some concerns" else "High"
          }
        }
      }
      # Part 2: appropriateness of the analysis
      p2 <- if (yes(q["2.6"])) "Low" else {
        if (!need(q["2.7"])) return(NA)
        if (no(q["2.7"])) "Some concerns" else "High"
      }
      if (p1 == "High" || p2 == "High") "High" else if (p1 == "Low" && p2 == "Low") "Low" else "Some concerns"
    },
    D3 = {
      q1 <- g("3.1"); if (!need(q1)) return(NA)
      if (yes(q1)) return("Low")
      q2 <- g("3.2"); if (!need(q2)) return(NA)
      if (yes(q2)) return("Low")
      q3 <- g("3.3"); if (!need(q3)) return(NA)
      if (no(q3)) return("Some concerns")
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
