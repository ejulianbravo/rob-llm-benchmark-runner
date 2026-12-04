# List every path through the RoB 2 and ROBINS-E algorithm code, for a person
# to check against the algorithm figures in the official documents.
#
# The code is run with answers that record which questions it reads; at each
# step every answer option is tried for the next question the code asks for.
# Answers that lead to the same result are grouped (e.g. "Y/PY"), and a
# question whose answer does not change the result at that point is left out
# of the path. The result is one
# row per path: the answers along the path and the judgement the code gives.
# "(no branch)" means the code returns no judgement (the figure has no arrow
# for that answer).

PATH_SPECS <- list(
  rob2 = list(
    list(domain = "D1", fig = "cribsheet p. 6", order = c("1.2", "1.1", "1.3")),
    list(domain = "D2", effect = "assignment", fig = "cribsheet p. 10",
         order = c("2.1", "2.2", "2.3", "2.4", "2.5", "2.6", "2.7")),
    list(domain = "D2", effect = "adherence", fig = "cribsheet p. 13",
         order = c("2.1", "2.2", "2.3", "2.4", "2.5", "2.6"), extra = c("2.3", "2.4", "2.5")),
    list(domain = "D3", fig = "cribsheet p. 16", order = c("3.1", "3.2", "3.3", "3.4")),
    list(domain = "D4", fig = "cribsheet p. 19", order = c("4.1", "4.2", "4.3", "4.4", "4.5")),
    list(domain = "D5", fig = "cribsheet p. 23", order = c("5.2", "5.3", "5.1"))),
  robinse = list(
    list(domain = "D1", variant = "a", fig = "ROBINS-E p. 25", order = c("1.1", "1.3", "1.2", "1.4")),
    list(domain = "D1", variant = "b", fig = "ROBINS-E p. 28", order = c("1.1", "1.2", "1.3", "1.4", "1.5")),
    list(domain = "D2", fig = "ROBINS-E p. 35", order = c("2.1", "2.2", "2.3", "2.4")),
    list(domain = "D3", fig = "ROBINS-E p. 43", order = paste0("3.", 1:7)),
    list(domain = "D4", fig = "ROBINS-E p. 46", order = c("4.1", "4.2")),
    list(domain = "D5", fig = "ROBINS-E p. 52", order = paste0("5.", 1:10)),
    list(domain = "D6", fig = "ROBINS-E p. 55", order = c("6.1", "6.2", "6.3")),
    list(domain = "D7", fig = "ROBINS-E p. 62", order = paste0("7.", 1:5)))
)

# Answer options per question. RoB 2: Y, PY, PN, N, NI (and NA for 2.3-2.5 in
# the adherence version). ROBINS-E: the options on the arrows of each figure
# (strong/weak forms only where the tool uses them).
YN <- c("Y", "PY", "PN", "N", "NI")
YW <- c("Y", "PY", "WN", "SN", "NI")     # yes / weak no / strong no
NW <- c("PN", "N", "WY", "SY", "NI")     # no / weak yes / strong yes
ROBINSE_OPTIONS <- list(
  a = c("1.1" = "YW", "1.2" = "YW", "1.3" = "YN", "1.4" = "Y4"),
  b = c("1.1" = "YN", "1.2" = "YW", "1.3" = "YW", "1.4" = "YN", "1.5" = "Y4"),
  other = c("2.1" = "YW", "2.2" = "NW", "2.3" = "NW", "2.4" = "NW",
            "3.7" = "YW", "5.5" = "NW", "5.6" = "NW", "5.7" = "Y4", "5.8" = "YW", "5.9" = "YW", "5.10" = "Y4",
            "6.3" = "NW"))
option_set <- function(code) switch(code, YN = YN, YW = YW, NW = NW, Y4 = c("Y", "PY", "PN", "N"))
robinse_options <- function(q, variant) {
  tab <- c(if (!is.null(variant)) ROBINSE_OPTIONS[[variant]], ROBINSE_OPTIONS$other)
  if (q %in% names(tab)) option_set(tab[[q]]) else YN
}

# Answers that record which questions the algorithm reads.
.read_log <- new.env()
`[.logged_answers` <- function(x, i) {
  .read_log$q <- c(.read_log$q, i)
  unclass(x)[i]
}
run_logged <- function(f, answers) {
  .read_log$q <- character(0)
  a <- structure(answers, class = "logged_answers")
  r <- f(a)
  list(result = r, read = unique(.read_log$q))
}

# Build the decision tree: at each step, branch on the first question the
# algorithm asked for that has no answer yet; stop when it gives a judgement
# or asks for nothing more.
explore <- function(f, order, opts, answers = stats::setNames(character(0), character(0))) {
  run <- run_logged(f, answers)
  if (!is.na(run$result)) return(list(leaf = run$result))
  missing_q <- setdiff(run$read, names(answers))
  if (!length(missing_q)) return(list(leaf = "(no branch)"))
  q <- missing_q[1]
  opts_q <- if (is.function(opts)) opts(q) else opts
  kids <- lapply(opts_q, function(o) explore(f, order, opts, c(answers, stats::setNames(o, q))))
  if (all(vapply(kids, identical, TRUE, kids[[1]]))) return(kids[[1]])
  groups <- list(); labels <- character(0)
  for (i in seq_along(kids)) {
    hit <- which(vapply(groups, identical, TRUE, kids[[i]]))
    if (length(hit)) labels[hit] <- paste(labels[hit], opts_q[i], sep = "/")
    else { groups[[length(groups) + 1]] <- kids[[i]]; labels <- c(labels, opts_q[i]) }
  }
  list(question = q, branches = stats::setNames(groups, labels))
}

# One row per path; the answers are listed in the order the figure reads them.
flatten_tree <- function(tree, order, prefix = character(0), qs = character(0)) {
  if (!is.null(tree$leaf)) {
    o <- order(match(qs, order))
    return(data.frame(path = paste(prefix[o], collapse = " ; "), result = tree$leaf))
  }
  do.call(rbind, lapply(names(tree$branches), function(lab)
    flatten_tree(tree$branches[[lab]], order, c(prefix, paste0(tree$question, " = ", lab)), c(qs, tree$question))))
}

algorithm_paths <- function() {
  out <- list()
  for (inst in names(PATH_SPECS)) for (sp in PATH_SPECS[[inst]]) {
    opts <- local({ ex <- sp$extra; inst_ <- inst; v <- sp$variant
                    function(q) if (inst_ == "rob2") { if (q %in% ex) c(YN, "NA") else YN }
                                else robinse_options(q, v) })
    f <- if (inst == "rob2") function(a) rob2_algorithm(sp$domain, a, sp$effect %||% "assignment")
         else function(a) robinse_algorithm(sp$domain, a, sp$variant)
    p <- flatten_tree(explore(f, sp$order, opts), sp$order)
    p <- p[order(p$path), ]
    out[[length(out) + 1]] <- data.frame(
      instrument = if (inst == "rob2") "RoB 2" else "ROBINS-E",
      domain = paste0(sp$domain, if (!is.null(sp$effect)) paste0(" (", sp$effect, ")") else "",
                      if (!is.null(sp$variant)) paste0(" (variant ", sp$variant, ")") else ""),
      figure = sp$fig, path_no = seq_len(nrow(p)), p, stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}
