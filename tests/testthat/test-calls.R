# Offline tests: requests are built and responses are mocked; nothing is sent.
# The mocked response bodies are constructed by hand to follow each provider's
# documented response shape. They are not real model outputs.

withr::local_envvar(ANTHROPIC_API_KEY = "test-a", OPENAI_API_KEY = "test-o", GEMINI_API_KEY = "test-g")

body_of <- function(req) req$body$data
build <- function(m, pdf) do.call(build_request, c(list(m, pdf_path = pdf), call_args))

test_that("Anthropic request: manual PDFs, then cached prompt, study PDF, target", {
  b <- body_of(build(models$claude, make_pdf()))
  content <- b$messages[[1]]$content
  expect_equal(vapply(content, `[[`, "", "type"), c("document", "document", "text", "document", "text"))
  expect_equal(content[[1]]$source$media_type, "application/pdf")
  expect_equal(content[[3]]$cache_control$type, "ephemeral")
  expect_null(content[[2]]$cache_control)
  expect_equal(content[[4]]$source$media_type, "application/pdf")
  expect_null(b$temperature)
})

test_that("OpenAI request: Responses API, store = FALSE, PDF as input_file", {
  req <- build(models$gpt, make_pdf())
  b <- body_of(req)
  expect_match(req$url, "/v1/responses$")
  expect_false(b$store)
  types <- vapply(b$input[[1]]$content, `[[`, "", "type")
  expect_equal(types, c("input_file", "input_file", "input_text", "input_file", "input_text"))
  expect_match(b$input[[1]]$content[[1]]$file_data, "^data:application/pdf;base64,")
})

test_that("Google request: params go in generationConfig, PDF inline", {
  m <- models$gemini; m$params <- list(temperature = 0)
  b <- body_of(build(m, make_pdf()))
  expect_equal(b$generationConfig$temperature, 0)
  expect_equal(b$contents[[1]]$parts[[1]]$inlineData$mimeType, "application/pdf")
  expect_equal(b$contents[[1]]$parts[[4]]$inlineData$mimeType, "application/pdf")
})

test_that("Keys are redacted when printed; dry run needs no key", {
  req <- build(models$claude, make_pdf())
  expect_false(grepl("test-a", paste(capture.output(print(req)), collapse = "\n")))
  withr::with_envvar(c(ANTHROPIC_API_KEY = ""), {
    dry <- do.call(run_call, c(list(study_id = "T", instrument = "rob2", model = models$claude,
                                    run_number = 1, prompt_version = "t", pdf_path = make_pdf(),
                                    out_dir = withr::local_tempdir(), perform = FALSE), call_args))
    expect_true(dry$row$request_mb > 0)
  })
})

fake <- list(
  claude = list(model = "claude-fable-5-2", stop_reason = "end_turn",
                content = list(list(type = "thinking", thinking = "..."),
                               list(type = "text", text = "{\"ok\":true}")),
                usage = list(input_tokens = 100, output_tokens = 200,
                             cache_read_input_tokens = 900, cache_creation_input_tokens = 0,
                             output_tokens_details = list(thinking_tokens = 150))),
  gpt = list(model = "gpt-6.2-astra", status = "completed",
             output = list(list(type = "reasoning"),
                           list(type = "message",
                                content = list(list(type = "output_text", text = "{\"ok\":true}")))),
             usage = list(input_tokens = 1000, output_tokens = 300,
                          output_tokens_details = list(reasoning_tokens = 100),
                          input_tokens_details = list(cached_tokens = 800))),
  gemini = list(modelVersion = "gemini-4-argon",
                candidates = list(list(finishReason = "STOP",
                                       content = list(parts = list(list(text = "...", thought = TRUE),
                                                                   list(text = "{\"ok\":true}"))))),
                usageMetadata = list(promptTokenCount = 1000, candidatesTokenCount = 250,
                                     thoughtsTokenCount = 50, cachedContentTokenCount = 700))
)
expected_tokens <- list(claude = c(1000, 200), gpt = c(1000, 300), gemini = c(1000, 300))

one_call <- function(m, out, study = "TEST_001", run = 1) {
  do.call(run_call, c(list(study_id = study, instrument = "rob2", model = m, run_number = run,
                           prompt_version = "test", pdf_path = make_pdf(), out_dir = out), call_args))
}

for (lab in names(fake)) {
  test_that(paste("Successful call stores raw output; tokens on one definition:", lab), {
    out <- withr::local_tempdir()
    httr2::local_mocked_responses(function(req) mock_json(fake[[lab]]))
    row <- one_call(models[[lab]], out)
    expect_equal(row$status, "ok")
    expect_true(file.exists(row$raw_file))
    expect_match(row$raw_file, models[[lab]]$model_id, fixed = TRUE)
    expect_equal(c(row$input_tokens, row$output_tokens), expected_tokens[[lab]])
    expect_equal(row$reasoning_tokens, c(claude = 150, gpt = 100, gemini = 50)[[lab]])
    expect_identical(readBin(row$raw_file, "raw", 1e6),
                     charToRaw(as.character(jsonlite::toJSON(fake[[lab]], auto_unbox = TRUE))))
    expect_equal(response_text(models[[lab]]$provider, jsonlite::fromJSON(row$raw_file, simplifyVector = FALSE)),
                 "{\"ok\":true}")
    expect_match(row$manuals_sha256, "^m1=.*;m2=")
    expect_match(row$settings, "endpoint")
    expect_error(one_call(models[[lab]], out), "not overwriting")
  })
}

test_that("HTTP error is kept in errors/, does not use up the run number", {
  out <- withr::local_tempdir()
  httr2::local_mocked_responses(function(req) mock_json(list(error = list(message = "bad request")), 400))
  row <- one_call(models$claude, out)
  expect_equal(row$status, "http_error")
  expect_true(is.na(row$raw_file))
  expect_true(file.exists(row$error_file))
  expect_match(row$error, "bad request")
  httr2::local_mocked_responses(function(req) mock_json(fake$claude))
  expect_equal(one_call(models$claude, out)$status, "ok")   # run 1 can still be made
})

test_that("Only transient HTTP errors are set to be retried", {
  # httr2's mocking skips the retry loop, so the retry policy is checked directly.
  res <- do.call(run_call, c(list(study_id = "T", instrument = "rob2", model = models$claude,
                                  run_number = 1, prompt_version = "t", pdf_path = make_pdf(),
                                  out_dir = withr::local_tempdir(), perform = FALSE), call_args))
  is_transient <- res$request$policies$retry_is_transient
  expect_equal(res$request$policies$retry_max_tries, 3)
  expect_true(is_transient(httr2::response(529)))
  expect_true(is_transient(httr2::response(429)))
  expect_false(is_transient(httr2::response(400)))
  expect_false(is_transient(httr2::response(200)))
})

test_that("Network error and timeout are logged without a raw file", {
  out <- withr::local_tempdir()
  httr2::local_mocked_responses(function(req) stop("Timeout was reached: operation timed out"))
  row <- one_call(models$gpt, out)
  expect_equal(row$status, "timeout")
  expect_true(is.na(row$raw_file))
  httr2::local_mocked_responses(function(req) stop("Could not resolve host"))
  expect_equal(one_call(models$gpt, out)$status, "network_error")
})

test_that("Google prompt block is recorded as the finish reason", {
  out <- withr::local_tempdir()
  blocked <- list(promptFeedback = list(blockReason = "SAFETY"),
                  usageMetadata = list(promptTokenCount = 1000), modelVersion = "gemini-4-argon")
  httr2::local_mocked_responses(function(req) mock_json(blocked))
  row <- one_call(models$gemini, out)
  expect_equal(row$finish_reason, "PROMPT_BLOCKED:SAFETY")
  expect_true(file.exists(row$raw_file))
})

test_that("Oversized requests are refused before sending", {
  out <- withr::local_tempdir()
  m <- models$claude; m$max_request_mb <- 0
  expect_equal(one_call(m, out)$status, "too_large")
})

test_that("Run log appends rows", {
  out <- withr::local_tempdir()
  httr2::local_mocked_responses(function(req) mock_json(fake$claude))
  log <- file.path(out, "run_log.csv")
  append_run_log(one_call(models$claude, out, "A"), log)
  append_run_log(one_call(models$claude, out, "B"), log)
  expect_equal(nrow(utils::read.csv(log)), 2)
})

test_that("Google streaming: request uses the stream endpoint; stream saved unchanged and read back", {
  req <- build(models$gemini, make_pdf())
  expect_match(req$url, ":streamGenerateContent\\?alt=sse$")
  sse <- paste0(
    'data: {"candidates":[{"content":{"parts":[{"text":"thinking...","thought":true}],"role":"model"}}],"modelVersion":"gemini-4-argon"}\r\n\r\n',
    'data: {"candidates":[{"content":{"parts":[{"text":"{\\"ok\\":"}],"role":"model"}}],"modelVersion":"gemini-4-argon"}\r\n\r\n',
    'data: {"candidates":[{"content":{"parts":[{"text":"true}"}],"role":"model"},"finishReason":"STOP"}],',
    '"usageMetadata":{"promptTokenCount":1000,"candidatesTokenCount":250,"thoughtsTokenCount":50},"modelVersion":"gemini-4-argon"}\r\n\r\n')
  out <- withr::local_tempdir()
  httr2::local_mocked_responses(function(req) httr2::response(
    status_code = 200, headers = list(`Content-Type` = "text/event-stream"), body = charToRaw(sse)))
  row <- one_call(models$gemini, out)
  expect_equal(row$status, "ok")
  expect_match(row$raw_file, "\\.sse$")
  expect_identical(readBin(row$raw_file, "raw", 1e6), charToRaw(sse))
  body <- read_raw_body("google", row$raw_file)
  expect_equal(response_text("google", body), "{\"ok\":true}")
  expect_equal(c(row$input_tokens, row$output_tokens, row$reasoning_tokens), c(1000, 300, 50))
  expect_equal(row$finish_reason, "STOP")
})

sse_hop <- function(text, finish, prompt, cand, thoughts, token = NULL) {
  chunk <- list(candidates = list(list(content = list(parts = list(list(text = text)), role = "model"),
                                       finishReason = finish)),
                usageMetadata = list(promptTokenCount = prompt, candidatesTokenCount = cand, thoughtsTokenCount = thoughts),
                modelVersion = "gemini-4-carbon")
  if (!is.null(token)) chunk$continuationToken <- token
  paste0("data: ", jsonlite::toJSON(chunk, auto_unbox = TRUE), "\r\n\r\n")
}

test_that("Google long decode: CONTINUATION is followed with the token; every hop saved unchanged and joined", {
  hop1 <- sse_hop('{"ok":', "CONTINUATION", 1000, 10, 65000, token = "TOK1")
  hop2 <- sse_hop('true}', "STOP", 1000, 20, 5000)
  sent <- list()
  out <- withr::local_tempdir()
  httr2::local_mocked_responses(function(req) {
    sent[[length(sent) + 1]] <<- req$body$data
    body <- if (is.null(req$body$data$continuationToken)) hop1 else hop2
    httr2::response(status_code = 200, headers = list(`Content-Type` = "text/event-stream"), body = charToRaw(body))
  })
  row <- one_call(models$gemini, out)
  expect_equal(row$status, "ok")
  expect_length(sent, 2)
  expect_null(sent[[1]]$continuationToken)
  expect_equal(sent[[2]]$continuationToken, "TOK1")
  expect_identical(sent[[2]]$contents, sent[[1]]$contents)  # same request, nothing appended
  expect_identical(readBin(row$raw_file, "raw", 1e6), charToRaw(hop1))
  expect_identical(readBin(hop_path(row$raw_file, 2), "raw", 1e6), charToRaw(hop2))
  body <- read_raw_body("google", row$raw_file)
  expect_equal(response_text("google", body), "{\"ok\":true}")
  expect_equal(row$finish_reason, "STOP")
  expect_equal(c(row$input_tokens, row$output_tokens, row$reasoning_tokens), c(2000, 70030, 70000))
  expect_equal(jsonlite::fromJSON(row$usage_raw)$hops, 2)
  expect_equal(jsonlite::fromJSON(row$settings)$max_hops, models$gemini$max_hops %||% 4)
  expect_error(one_call(models$gemini, out), "not overwriting")
})

test_that("Google long decode: a failed hop keeps the saved hops and is logged, not retried", {
  hop1 <- sse_hop('{"ok":', "CONTINUATION", 1000, 10, 65000, token = "TOK1")
  n <- 0
  out <- withr::local_tempdir()
  httr2::local_mocked_responses(function(req) {
    n <<- n + 1
    if (is.null(req$body$data$continuationToken))
      httr2::response(status_code = 200, headers = list(`Content-Type` = "text/event-stream"), body = charToRaw(hop1))
    else mock_json(list(error = list(code = 400, message = "bad token")), 400)
  })
  row <- one_call(models$gemini, out)
  expect_equal(row$status, "continuation_error")
  expect_match(row$error, "Hop 2: HTTP 400")
  expect_true(file.exists(row$raw_file)); expect_true(file.exists(row$error_file))
  expect_false(file.exists(hop_path(row$raw_file, 2)))
  expect_equal(n, 2)
  expect_equal(row$finish_reason, "CONTINUATION")
})

test_that("Google long decode: stops at max_hops", {
  m <- models$gemini; m$max_hops <- 2
  out <- withr::local_tempdir()
  httr2::local_mocked_responses(function(req) httr2::response(status_code = 200,
    headers = list(`Content-Type` = "text/event-stream"),
    body = charToRaw(sse_hop("x", "CONTINUATION", 10, 1, 1, token = "T"))))
  row <- one_call(m, out)
  expect_equal(row$status, "continuation_error")
  expect_match(row$error, "max_hops")
  expect_true(file.exists(hop_path(row$raw_file, 2)))
})

test_that("A stored .json output also blocks the same Gemini call made now as .sse", {
  out <- withr::local_tempdir()
  old <- sub("\\.sse$", ".json", raw_path(out, "rob2", "TEST_001", models$gemini, 1))
  dir.create(dirname(old), recursive = TRUE); writeLines("{}", old)
  expect_error(one_call(models$gemini, out), "not overwriting")
})

test_that("Model config: two arms of three models, one per provider in each", {
  m <- load_models(file = file.path(root, "config", "models.yaml"))
  expect_setequal(models_in_arm("top", file.path(root, "config", "models.yaml")), c("claude", "gpt", "gemini"))
  expect_setequal(models_in_arm("mid", file.path(root, "config", "models.yaml")), c("sonnet", "sol", "hydrogen"))
  for (a in c("top", "mid")) {
    prov <- vapply(m[models_in_arm(a, file.path(root, "config", "models.yaml"))], `[[`, "", "provider")
    expect_setequal(prov, c("anthropic", "openai", "google"))
  }
  expect_false(any(vapply(m, function(x) "temperature" %in% names(x$params), TRUE)))
})
