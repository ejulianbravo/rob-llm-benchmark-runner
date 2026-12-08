# Changelog

All changes to the runner are recorded here. Versions are git tags.

## Unreleased

- Moved the concept notebook and its files into `concept/`.
- Added the runner layout (`R/`, `config/`, `prompts/`, `manuals/`, `parse/`), README and `.gitignore`.
- Call functions (`R/`): one request builder per provider (Anthropic Messages API, OpenAI Responses API, Google generateContent); PDF sent as a file; manuals and instrument prompt placed first so providers can cache them; raw response saved unchanged and never overwritten; run log with model returned, tokens, cache use, timing and hashes of PDF, manuals, prompt and target.
- `config/models.yaml` with provisional model IDs (to be fixed after the cost test).
- Offline tests (`tests/testthat/`) with mocked responses.
- `CLAUDE.md` with working rules and design summary.
- Batch runner (`R/run_batch.R`): plans every call still to make with a rough cost estimate; sends nothing unless `dry_run = FALSE` and an approved budget covers the estimate; refuses benchmark runs until prompts are frozen and manual texts checked; resumes by skipping calls already stored; run 1 completes before run 2.
- Inputs (`R/inputs.R`): frozen studies table, PDF hash check, manuals from the manifest with text-hash check, prompts with version and status.
- Instrument specs (`prompts/specs/`) and draft prompts (`prompts/`, version 0.1, status draft).
- Manuals manifest with citations, editions, URLs and PDF hashes; scripts to extract and record checked texts.
- Parser (`parse/parse_outputs.R`): one table per instrument in the schema's layout plus a quotations table; values kept as written, out-of-range values flagged; unreadable answers kept as rows.
- Quotation check (`parse/check_quotes.R`) against text extracted from the same PDF.
- Changes after review: HTTP error bodies go to `outputs/errors/` and do not use up the run number; token columns have one definition across providers, with the provider's usage record kept; Google prompt blocks recorded as finish reason; settings fixed in code recorded in the log; cache breakpoint moved after the instrument prompt; a hash per manual; raw file names include the model ID; lock per call; dry runs need no key; request size checked before sending; timeout default 1800 s.
- NOS: the model states the choices the scale leaves to reviewers (comparability factors, follow-up length, adequate follow-up) in `review_choices`; the source reviews' own definitions are not sent.
- PDF text now extracted in reading order with poppler's pdftotext (`pdf_pages_text()`), for the manuals and the quotation check; pdftools kept the page layout and mixed the lines of two-column pages.
- Manuals are now sent as the official PDF files, hash-checked against the manifest, instead of extracted text: in the text, tables lost their structure, algorithm figures were lost and the NOS star symbol was garbled. Manifest reduced to PDF columns; the text extraction and check scripts removed. Cost estimate counts manual pages.
- Model settings checked against provider documentation (2026-11-23): output limits raised (64K Claude and GPT, 32,768 Gemini non-streaming); reasoning level set to high for all three (proposal); no temperature sent. All three models have about 1M tokens of context; Anthropic allows up to 600 PDF pages per request at that context size.
- `scripts/cost_test.R`: plans the cost test (one development study per instrument, all models, run 1), sends only with `--run` (or, in RStudio, `options(cost_test.run = TRUE)`) and within US$30, then reports tokens, timing, parse status and cost from returned tokens.
- Anthropic thinking tokens now read from `output_tokens_details.thinking_tokens` (seen in the cost test).
- Cost-estimate figures in `config/models.yaml` replaced by values measured in the cost test (15 calls, 2026-12-01).
- Gemini is called in streaming mode (`streamGenerateContent?alt=sse`), which raises its output limit from 32,768 to 65,536 tokens; the stream is saved unchanged as `.sse` and read back by merging its chunks (`read_raw_body()`). In the cost test one Gemini answer used 21,400 tokens.
- Quotation check has three levels (decision log D151-D152): exact match; `words_on_page` (at least 90% of the quotation's words on the cited page or the page before or after, order not checked, quotations of 5 words or more); `not_found`, which alone goes to review by hand. New column `quote_word_share`. In the cost test, 50 of the 58 quotations that failed the exact match pass the second level.
- Prompts version 0.2 (draft): quoting rules in the output format: each quote is one continuous passage copied exactly, no ellipses, no text joined from different places; table and figure quotes start with the label as printed; page numbers count the pages of the PDF file.
- `analysis/nos_choices.R`: NOS reviewer choices side by side (source reviewers, where reported, and each model), a coding sheet for whether each model's choice matches the reviewers', and counts of choice match by star match for the choice-dependent items (C; OE2 and OE3 in the cohort form).
- ROBINS-I and ROBINS-E: the model lists the confounding domains it treats as important, each with whether the study's analysis controlled for it (`confounding_domains`; prompts 0.2, draft). Parsed into `confounding_domains` (text, as written) and `n_confounding_domains`. `analysis/confounders.R` shows the lists side by side with the source review's list (where reported) and Domain 1 judgements, and makes a sheet to code by hand whether each list matches the review's.
- `scripts/prompt_test.R`: runs prompts 0.2 on the five development studies with all three models (run 1), writing to `outputs/prompt-0.2/` so the cost-test outputs stay as they are; then parses, runs the quotation check and prints the confounding-domain tables. Sends only with `--run` (or `options(prompt_test.run = TRUE)` in RStudio), within US$25.
- Quotation check: a leading table or figure label ("Table 2", "Figure 1") is also tried removed for the exact match, since the prompt asks for the label and the text layer does not put it next to the row. In the prompt test, 19 more quotations matched exactly; no level got worse.
- Model set confirmed (gpt-6.2-astra, claude-fable-5-2, gemini-4-argon); "provisional" removed from the config and CLAUDE.md.
- Analysis script (draft, not frozen): `analysis/scales.R` (category scales and mapping), `analysis/agreement.R` (kappa, AC1/AC2, Brennan-Prediger, exact agreement, ICC(A,1); cluster bootstrap), `analysis/rules.R` (overall rules as in the dataset; RoB 2 algorithms), `analysis/prepare.R` (reference and model tables to pairs), `analysis/run_analysis.R` (all prespecified analyses; disagreement-review sample; signalling-question agreement). Coefficients checked against irrCAC 1.4 and irr. Tested on a simulated benchmark only. Not yet included: ROBINS-E algorithms, sample-size projection.
- ROBINS-E algorithms (`robinse_algorithm()`, from the figures in the 24 March 2024 document) and the comparison of algorithm-derived with direct domain judgements for RoB 2 and ROBINS-E (`algorithm_consistency` table; agreement of the algorithm-derived judgements with the reference). RoB 2 algorithms checked against the cribsheet figures; fixed Domain 3 (3.3 N/PN gives Low) and Domain 2 adherence (NA answers to 2.3-2.5 as in the cribsheet). On the prompt-test answers, the algorithms reproduce all 36 RoB 2 and ROBINS-E domain judgements.
- Sample-size projection (`analysis/sample_size.R`): studies needed for a 95% CI half-width of 0.10 and 0.15 for kappa, per instrument, model and level, under the pilot's category proportions (clustered resampling of sources and studies) and equal proportions (same kappa; design effect from the first scenario); closed-form sizes for unweighted kappa (kappaSize) as a check.
- Sensitivity analyses now run on run 1 and run 2 (Edward, D163).
- Comments record Edward's decisions on the ROBINS-E Domain 1 gap (NI to 1.3 after WN to 1.1 treated like N/PN) and the sample-size method (D164); no change in behaviour.
- `analysis/algorithm_paths.R`: lists every path through the RoB 2 and ROBINS-E algorithm code (255 paths) for a second person to check against the figures. The algorithms now read each answer only where they use it (no change in results; tests unchanged) and RoB 2 Domain 2 (adherence) no longer requires 2.4 and 2.5 when 2.3 already leads to 2.6, as in the cribsheet figure.
- RoB 2 and ROBINS-E algorithm code checked by Edward against the figures (all 248 paths match); comments updated. No code change.
- Gemini 4 Argon training cut-off: not published; its release date (September 2026) is used as an upper bound in the exploratory analysis by publication year.
- Second, mid-tier arm (D171): Claude Sonnet 5.5, GPT-6.2 Sol, Gemini 3.8 Flash in `config/models.yaml` (`arm: mid`; limits and prices checked 2026-12-07; tokens per page and output length assumed until measured). `models_in_arm()`; cost and prompt test scripts limited to the top tier; `scripts/mid_tier_test.R` for the mid-tier development test (needs approval). Analysis covers six models and labels each result with its arm.
- Fixed: named manual vectors were serialised as a JSON object instead of an array.

## v0.1-concept (9 Dec 2025)

- Concept notebook: RoB 2 for cluster-randomised trials in R with `httr2`; text extracted with `pdftools`; one extraction call plus one call per domain (OpenAI).
