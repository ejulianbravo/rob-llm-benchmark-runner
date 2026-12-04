# Category scales for each instrument, and the mapping from text as written
# (by the models or in the reference tables) to one category name.
#
# Values are matched without regard to case or surrounding spaces. A value that
# does not map to the scale counts as missing (protocol: "values outside the
# instrument's categories ... recorded as missing").
#
# Decisions written here (to confirm before freezing):
#   - ROBINS-E "Low (except for concerns about uncontrolled confounding)" is
#     counted as Low: the reference tables (robvis figures) have no such
#     category. How often models use it is reported (count_low_except()).
#   - ROBINS-I "No information" is a valid answer but has no place on the
#     ordered scale: pairs where either side is "No information" are left out
#     of the agreement statistics and counted separately (protocol, Agreement).

SCALES <- list(
  rob2     = list(levels = c("Low", "Some concerns", "High"), ordered = TRUE,
                  high = "High",
                  domains = paste0("d", 1:5)),
  robinsi  = list(levels = c("Low", "Moderate", "Serious", "Critical"), ordered = TRUE,
                  high = c("Serious", "Critical"), no_info = "No information",
                  domains = paste0("d", 1:7)),
  robinse  = list(levels = c("Low", "Some concerns", "High", "Very high"), ordered = TRUE,
                  high = c("High", "Very high"),
                  domains = paste0("d", 1:7)),
  probast  = list(levels = c("Low", "Unclear", "High"), ordered = FALSE,
                  high = "High",
                  domains = paste0("d", 1:4, "_rob"), app_domains = paste0("d", 1:3, "_app")),
  nos      = list(items_one = c("s1", "s2", "s3", "s4", "oe1", "oe2", "oe3"), item_c = "c")
)

# Map text to the scale's category names; anything else becomes NA.
to_scale <- function(x, instrument) {
  sc <- SCALES[[instrument]]
  x <- trimws(as.character(x))
  low <- tolower(x)
  if (identical(instrument, "robinse")) low[grepl("^low \\(except", low)] <- "low"
  ok <- c(sc$levels, sc$no_info)
  out <- ok[match(low, tolower(ok))]
  out
}

count_low_except <- function(x) sum(grepl("^\\s*low \\(except", tolower(as.character(x))), na.rm = TRUE)

# NOS stars as numbers; anything that is not a whole number in range becomes NA.
to_stars <- function(x, max_stars) {
  n <- suppressWarnings(as.numeric(as.character(x)))
  n[!is.na(n) & (n < 0 | n > max_stars | n != round(n))] <- NA
  n
}

is_high <- function(x, instrument) ifelse(is.na(x), NA, x %in% SCALES[[instrument]]$high)
