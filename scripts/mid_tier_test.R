# Mid-tier test: prompts 0.2 on the same development studies (one per
# instrument), the three mid-tier models (Claude Sonnet 5.5, GPT-6.2 Sol,
# Gemini 3.8 Flash), run 1. Checks that they accept the largest calls and
# measures tokens per page and output length, which replace the assumptions in
# config/models.yaml (D171). Needs Edward's approval of the spend (estimate
# about US$5; limit set at US$10). Outputs go to outputs/mid-tier-test/.

for (f in c(list.files("R", pattern = "\\.R$", full.names = TRUE), list.files("parse", pattern = "\\.R$", full.names = TRUE))) source(f)
budget_usd <- 10
out_dir <- "outputs/mid-tier-test"
send <- "--run" %in% commandArgs(trailingOnly = TRUE) || isTRUE(getOption("mid_tier_test.run"))

plans <- lapply(INSTRUMENTS, function(i) run_batch(i, model_labels = models_in_arm("mid"), runs = 1, set = "development", dry_run = TRUE, out_dir = out_dir))
plan <- do.call(rbind, plans)
print(plan[, c("model_label", "study_id", "pdf_pages", "manual_pages", "est_input_tokens", "est_usd")], row.names = FALSE)
total <- sum(plan$est_usd)
message(sprintf("Total estimate: US$%.2f for %d calls (budget US$%.0f).", total, nrow(plan), budget_usd))

if (!send) {
  message("Plan only. Nothing sent.")
} else {
if (total > budget_usd) stop("Estimate above budget; nothing sent.")
options(mid_tier_test.run = NULL)  # one approval per run
for (i in INSTRUMENTS) {
  run_batch(i, model_labels = models_in_arm("mid"), runs = 1, set = "development", dry_run = FALSE, approved_budget_usd = budget_usd, out_dir = out_dir)
}
for (f in list.files("analysis", pattern = "\\.R$", full.names = TRUE)) source(f)
res <- parse_outputs(file.path(out_dir, "run_log.csv"))
log <- utils::read.csv(file.path(out_dir, "run_log.csv"))
print(log[, c("call_id", "status", "duration_s", "input_tokens", "cache_read_tokens", "output_tokens", "reasoning_tokens", "finish_reason")], row.names = FALSE)
for (i in names(res$tables)) print(res$tables[[i]][, c("assessment_id", "parse_status", "parse_issues")], row.names = FALSE)

# Actual cost from the token counts the providers returned (list prices; cache
# discounts not applied, so this errs high where caching was used).
models <- load_models()
price_in <- vapply(log$model_label, function(l) models[[l]]$price_input_usd_per_m, 0)
price_out <- vapply(log$model_label, function(l) models[[l]]$price_output_usd_per_m, 0)
log$usd <- round(log$input_tokens / 1e6 * price_in + log$output_tokens / 1e6 * price_out, 3)
print(log[, c("call_id", "usd")], row.names = FALSE)
# Quotation check (three levels) against the development PDFs.
paths <- load_paths()
pdf_for <- function(sid) {
  inst <- res$quotes$instrument[match(sid, res$quotes$study_id)]
  st <- load_studies(paths$dev_dir, inst)
  study_pdf(paths$dev_dir, inst, st[st$study_id == sid, ])
}
q <- tryCatch(check_quotes(res$quotes, pdf_for), error = function(e) { message("Quotation check failed: ", conditionMessage(e)); NULL })
if (!is.null(q)) {
  print(table(q$model_label, q$quote_check))
  utils::write.csv(q, file.path(out_dir, "quotes_checked.csv"), row.names = FALSE)
}
for (i in intersect(c("robinsi", "robinse"), names(res$tables))) print(confounders_wide(res$tables[[i]]))
message(sprintf("Actual (from returned tokens, list prices): US$%.2f", sum(log$usd, na.rm = TRUE)))
}
