# Check each quotation against the text of the PDF the model received.
#
# The text is extracted in reading order with poppler's pdftotext
# (pdf_pages_text() in R/utils.R), so the check depends on the PDF's text
# layer. Three levels (decision log D151-D152), fixed before the benchmark:
#
#   1. Exact match (letters and digits only, see normalise_text()); a leading
#      table or figure label is also tried removed (decision log D157):
#        match_on_page     found on the page the model gave
#        match_other_page  found, but on another page
#   2. words_on_page     not found as one passage, but at least min_word_share
#                        (default 90%) of the quotation's words are on the cited
#                        page or the page before or after it. Word order is not
#                        checked. Only for quotations of at least min_words words.
#   3. not_found         neither of the above. Only these go to review by hand.
#
#   Also: no_text_layer (the PDF has almost no extractable text, e.g. a scan:
#   fewer than min_chars_per_page characters per page on average; RB_029 has
#   only a publisher footer, ~145 per page) and empty_quote.
#
# Why level 2: in the cost test (development studies, 2026-12-01) 54 of 58
# quotations that failed the exact match had at least 90% of their words on the
# cited page or the next/previous page. The causes were the PDF text layer, not
# the models: lines stored out of order, table cells joined across columns, text
# inside figures. The models read the page images, so they can quote text that
# the text layer has scrambled.
#
# A "not_found" is a flag for a person to check, not proof of an invented
# quotation. In the frozen dataset NOS_018, RE_013, RI_006 and RI_021 have text
# layers that extract in scrambled order, and RB_029 is a scan without text.
#
# quote_word_share gives the share of the quotation's words found on the cited
# page +/- 1 (NA when the page number is missing or outside the PDF).

normalise_text <- function(x) {
  x <- tolower(x)
  x <- gsub("ﬁ", "fi", x)
  x <- gsub("ﬂ", "fl", x)
  gsub("[^[:alnum:]]", "", x)
}

# Words (letters and digits) of a text; words hyphenated across a line break are joined.
text_words <- function(x) {
  x <- tolower(x)
  x <- gsub("ﬁ", "fi", x)
  x <- gsub("ﬂ", "fl", x)
  x <- gsub("-\\s*\\n\\s*", "", x)
  w <- unlist(strsplit(x, "[^[:alnum:]]+"))
  w[nzchar(w)]
}

# Remove a leading table or figure label ("Table 2:", "FIGURE 1", "Fig. 3").
strip_label <- function(x) {
  sub("^\\s*(table|fig(ure)?\\.?)\\s*[0-9]+[A-Za-z]?[.:]?\\s*", "", x, ignore.case = TRUE)
}

check_quotes <- function(quotes, pdf_for_study, min_chars_per_page = 300,
                         min_word_share = 0.9, min_words = 5) {
  if (!nrow(quotes)) return(quotes)
  quotes$quote_check <- NA_character_
  quotes$quote_word_share <- NA_real_
  for (sid in unique(quotes$study_id)) {
    raw <- pdf_pages_text(pdf_for_study(sid))
    pages <- normalise_text(raw)
    page_words <- lapply(raw, text_words)
    no_text <- mean(nchar(pages)) < min_chars_per_page
    idx <- which(quotes$study_id == sid)
    for (i in idx) {
      q <- normalise_text(quotes$quote[i])
      if (no_text) { quotes$quote_check[i] <- "no_text_layer"; next }
      if (is.na(q) || !nzchar(q)) { quotes$quote_check[i] <- "empty_quote"; next }
      pg <- suppressWarnings(as.integer(quotes$page[i]))
      pg_ok <- !is.na(pg) && pg >= 1 && pg <= length(pages)
      qw <- text_words(quotes$quote[i])
      if (pg_ok && length(qw)) {
        near <- unique(unlist(page_words[max(1, pg - 1):min(length(pages), pg + 1)]))
        quotes$quote_word_share[i] <- mean(qw %in% near)
      }
      hit <- grepl(q, pages, fixed = TRUE)
      # A quotation from a table or figure starts with its label ("Table 2",
      # "Figure 1"), as the prompt asks; the label is not next to the row in the
      # text layer, so the exact match is also tried without it.
      q_nolabel <- normalise_text(strip_label(quotes$quote[i]))
      if (nzchar(q_nolabel) && !identical(q_nolabel, q)) hit <- hit | grepl(q_nolabel, pages, fixed = TRUE)
      q_any <- c(q, if (nzchar(q_nolabel)) q_nolabel)
      quotes$quote_check[i] <- if (pg_ok && hit[pg]) {
        "match_on_page"
      } else if (any(hit) || any(vapply(q_any, grepl, logical(1), paste(pages, collapse = " "), fixed = TRUE))) {
        "match_other_page"
      } else if (pg_ok && length(qw) >= min_words && quotes$quote_word_share[i] >= min_word_share) {
        "words_on_page"
      } else "not_found"
    }
  }
  quotes
}
