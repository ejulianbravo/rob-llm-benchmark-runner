# Raw files: Anthropic and OpenAI return one JSON object (saved as .json).
# Google is called in streaming mode (server-sent events), because its output
# limit is 65,536 tokens per request when streaming and 32,768 otherwise; the
# stream is saved unchanged as .sse. read_raw_body() turns either into one
# parsed body.
#
# Google long decode: when maxOutputTokens is above 65,536, a response that
# reaches the per-request limit ends with finishReason CONTINUATION and a
# continuationToken. The runner then sends the same request with that token
# (run_call.R), and the model goes on from where it stopped; this is one
# generation split into hops, not a new question. Hop 1 is saved as the call's
# raw file; hop k (k >= 2) is saved next to it as <stem>__hop<k>.sse, each
# unchanged and before it is read. read_raw_body() joins the hops.

raw_ext <- function(provider) if (identical(provider, "google")) "sse" else "json"

read_raw_body <- function(provider, file) {
  if (!identical(raw_ext(provider), "sse")) {
    return(tryCatch(jsonlite::fromJSON(file, simplifyVector = FALSE), error = function(e) NULL))
  }
  bodies <- lapply(c(file, hop_files(file)), read_sse_file)
  if (length(bodies) == 1 || any(vapply(bodies, is.null, TRUE))) return(bodies[[1]])
  merge_gemini_hops(bodies)
}

read_sse_file <- function(file) {
  lines <- readLines(file, encoding = "UTF-8", warn = FALSE)
  data <- sub("^data: ?", "", lines[startsWith(lines, "data:")])
  chunks <- lapply(data, function(d) tryCatch(jsonlite::fromJSON(d, simplifyVector = FALSE), error = function(e) NULL))
  chunks <- Filter(Negate(is.null), chunks)
  if (!length(chunks)) {
    # Not a stream (e.g. an error body): try it as plain JSON
    return(tryCatch(jsonlite::fromJSON(file, simplifyVector = FALSE), error = function(e) NULL))
  }
  merge_gemini_chunks(chunks)
}

# Continuation hops stored next to a hop-1 raw file, in hop order.
hop_path <- function(raw_file, hop) sub("\\.sse$", sprintf("__hop%d.sse", hop), raw_file)
hop_files <- function(raw_file) {
  if (grepl("__hop[0-9]+\\.sse$", raw_file)) return(character())
  out <- character(); k <- 2
  while (file.exists(f <- hop_path(raw_file, k))) { out <- c(out, f); k <- k + 1 }
  out
}

# Join long-decode hops into one body: parts in order; finish reason, token and
# model version of the last hop; usage added across hops, because every hop is
# billed (input is billed again on each hop). firstHopPromptTokenCount keeps the
# prompt size; hops gives the number of hops. Nothing is changed or dropped.
merge_gemini_hops <- function(bodies) {
  parts <- unlist(lapply(bodies, function(b) if (length(b$candidates)) b$candidates[[1]]$content$parts), recursive = FALSE)
  last <- bodies[[length(bodies)]]
  fields <- unique(unlist(lapply(bodies, function(b) names(Filter(is.numeric, b$usageMetadata %||% list())))))
  usage <- lapply(stats::setNames(fields, fields), function(f) sum(vapply(bodies, function(b) as.numeric(b$usageMetadata[[f]] %||% 0), 0)))
  usage$firstHopPromptTokenCount <- bodies[[1]]$usageMetadata$promptTokenCount
  usage$hops <- length(bodies)
  finish <- if (length(last$candidates)) last$candidates[[1]]$finishReason else NULL
  list(modelVersion = last$modelVersion, usageMetadata = usage, promptFeedback = last$promptFeedback,
       continuationToken = last$continuationToken,
       n_chunks = sum(vapply(bodies, function(b) b$n_chunks %||% 0, 0)), hops = length(bodies),
       candidates = list(list(content = list(parts = parts), finishReason = finish)))
}

# Combine streamed chunks into the shape of a single generateContent response:
# all parts in order; the last finish reason, usage record, model version and
# prompt feedback seen. Nothing is changed or dropped.
merge_gemini_chunks <- function(chunks) {
  parts <- list(); finish <- NULL; usage <- NULL; version <- NULL; feedback <- NULL; token <- NULL
  for (ch in chunks) {
    cand <- if (length(ch$candidates)) ch$candidates[[1]] else NULL
    tok <- ch$continuationToken %||% cand$continuationToken
    if (!is.null(tok)) token <- tok
    if (!is.null(cand$content$parts)) parts <- c(parts, cand$content$parts)
    if (!is.null(cand$finishReason)) finish <- cand$finishReason
    if (!is.null(ch$usageMetadata)) usage <- ch$usageMetadata
    if (!is.null(ch$modelVersion)) version <- ch$modelVersion
    if (!is.null(ch$promptFeedback)) feedback <- ch$promptFeedback
  }
  body <- list(modelVersion = version, usageMetadata = usage, promptFeedback = feedback,
               continuationToken = token, n_chunks = length(chunks))
  if (length(parts) || !is.null(finish)) {
    body$candidates <- list(list(content = list(parts = parts), finishReason = finish))
  }
  body
}

# Read what we need from a raw response body (already parsed from JSON).
# These functions only read; they never change or repair the response.
# Anything missing comes back as NA.

response_text <- function(provider, body) {
  switch(provider,
    anthropic = {
      blocks <- Filter(function(b) identical(b$type, "text"), body$content %||% list())
      if (length(blocks) == 0) NA_character_ else paste(vapply(blocks, `[[`, "", "text"), collapse = "")
    },
    openai = {
      msgs <- Filter(function(o) identical(o$type, "message"), body$output %||% list())
      parts <- unlist(lapply(msgs, function(m) {
        Filter(function(p) identical(p$type, "output_text"), m$content %||% list())
      }), recursive = FALSE)
      if (length(parts) == 0) NA_character_ else paste(vapply(parts, `[[`, "", "text"), collapse = "")
    },
    google = {
      parts <- if (length(body$candidates)) body$candidates[[1]]$content$parts else NULL
      parts <- Filter(function(p) !is.null(p$text) && !isTRUE(p$thought), parts %||% list())
      if (length(parts) == 0) NA_character_ else paste(vapply(parts, `[[`, "", "text"), collapse = "")
    },
    stop("Unknown provider: ", provider, call. = FALSE)
  )
}

# Token columns have ONE meaning for every provider:
#   input_tokens       all input tokens, including tokens read from or written to cache
#   cache_read_tokens  input tokens served from cache (subset of input_tokens)
#   cache_write_tokens input tokens written to cache (subset of input_tokens; Anthropic only)
#   output_tokens      all output tokens, including reasoning/thinking tokens
#   reasoning_tokens   reasoning/thinking tokens (subset of output_tokens), where reported
# Providers report these differently; the conversions are below. The provider's
# own usage object is also kept unchanged in `usage_raw`.
response_meta <- function(provider, body) {
  num <- function(x) if (is.null(x)) NA_real_ else as.numeric(x)
  chr <- function(x) if (is.null(x)) NA_character_ else as.character(x)
  sum0 <- function(...) { v <- c(...); if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE) }
  meta <- switch(provider,
    anthropic = {
      # Anthropic's input_tokens EXCLUDES cache reads and writes; output_tokens
      # INCLUDES thinking, reported separately in output_tokens_details.
      u <- body$usage
      list(model_returned = chr(body$model),
           finish_reason = chr(body$stop_reason),
           input_tokens = sum0(num(u$input_tokens), num(u$cache_read_input_tokens),
                               num(u$cache_creation_input_tokens)),
           cache_read_tokens = num(u$cache_read_input_tokens),
           cache_write_tokens = num(u$cache_creation_input_tokens),
           output_tokens = num(u$output_tokens),
           reasoning_tokens = num(u$output_tokens_details$thinking_tokens))
    },
    openai = {
      # OpenAI's input_tokens INCLUDES cached tokens; output_tokens INCLUDES reasoning.
      u <- body$usage
      list(model_returned = chr(body$model),
           finish_reason = chr(body$incomplete_details$reason %||% body$status),
           input_tokens = num(u$input_tokens),
           cache_read_tokens = num(u$input_tokens_details$cached_tokens),
           cache_write_tokens = NA_real_,
           output_tokens = num(u$output_tokens),
           reasoning_tokens = num(u$output_tokens_details$reasoning_tokens))
    },
    google = {
      # Google's promptTokenCount INCLUDES cached tokens; candidatesTokenCount
      # EXCLUDES thinking (thoughtsTokenCount), so they are added. With long
      # decode, counts are summed over hops (billed tokens; see merge_gemini_hops).
      u <- body$usageMetadata
      cand <- if (length(body$candidates)) body$candidates[[1]] else NULL
      finish <- cand$finishReason %||%
        (if (!is.null(body$promptFeedback$blockReason))
           paste0("PROMPT_BLOCKED:", body$promptFeedback$blockReason) else NULL)
      list(model_returned = chr(body$modelVersion),
           finish_reason = chr(finish),
           input_tokens = num(u$promptTokenCount),
           cache_read_tokens = num(u$cachedContentTokenCount),
           cache_write_tokens = NA_real_,
           output_tokens = sum0(num(u$candidatesTokenCount), num(u$thoughtsTokenCount)),
           reasoning_tokens = num(u$thoughtsTokenCount))
    },
    stop("Unknown provider: ", provider, call. = FALSE)
  )
  usage <- switch(provider, anthropic = body$usage, openai = body$usage, google = body$usageMetadata)
  meta$usage_raw <- if (is.null(usage)) NA_character_ else
    as.character(jsonlite::toJSON(usage, auto_unbox = TRUE))
  meta
}

empty_meta <- function() {
  list(model_returned = NA_character_, finish_reason = NA_character_,
       input_tokens = NA_real_, cache_read_tokens = NA_real_, cache_write_tokens = NA_real_,
       output_tokens = NA_real_, reasoning_tokens = NA_real_, usage_raw = NA_character_)
}
