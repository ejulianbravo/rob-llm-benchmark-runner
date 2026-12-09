# Analysis scripts: guide for reviewers

These scripts carry out the protocol's statistical analysis. They have only been run on simulated data, because no benchmark runs exist yet. They are frozen before the first benchmark run. After that, any change is a dated, logged amendment.

## Where each protocol item is in the code

| Protocol item | Where |
|---|---|
| Category scales and order; ROBINS-E "Low (except for concerns about uncontrolled confounding)" counted as Low; "high" definitions | `scales.R` |
| Cohen's κ, Gwet's AC1/AC2, PABAK (Brennan–Prediger), exact agreement; weights | `agreement.R` (`coefficients_2r`, `weight_matrix`); weights chosen in `run_analysis.R` (`weights_for`) |
| Cluster bootstrap: source reviews, then studies within reviews; 5,000 replicates; seed 20261115; percentile 95% CIs | `agreement.R` (`cluster_boot`); settings in `run_analysis.R` (`ANALYSIS_SETTINGS`) |
| Primary: domain level (NOS one-star items, unweighted; comparability, linear), per model and instrument, run 1 (run 2 alongside) | `run_analysis.R`, `analysis == "primary"` |
| Secondary: overall level, per domain or item, NOS exact over eight items and total stars (mean absolute difference, ICC), PROBAST applicability | `run_analysis.R`, `"secondary"` and `"per_unit"`; ICC in `agreement.R` (`icc_a1`) |
| ROBINS-I "No information" left out of the statistics and counted separately | `run_analysis.R` (`drop_no_info`; `missing` table) |
| Missing ratings: complete case, rate reported; two sensitivity analyses | `run_analysis.R` (`missing` table; `worst_case`) |
| High-risk classification: sensitivity and specificity; cross-tabulations | `agreement.R` (`sens_spec_stats`); `run_analysis.R` (`"high_risk"`, `crosstabs` table) |
| Same-target subsets (Cochrane sources; RoB 2 Domain 2 by effect of interest) | `run_analysis.R`, `"same_target"` |
| The prespecified sensitivity analyses, on both runs | `run_analysis.R`, `"sensitivity"` |
| Run-to-run agreement; overall changed; domains crossing the high-risk threshold | `run_analysis.R`, `"run_to_run"` and `run_change` table |
| Model's own overall vs overall calculated from its domains (calculation rules as for the reference) | `rules.R` (`overall_from_domains`); `prepare.R`; `consistency` table |
| RoB 2 and ROBINS-E: official algorithms applied to the model's own signalling answers | `rules.R` (`rob2_algorithm`, `robinse_algorithm`); `algorithm_consistency` table, `"algorithm_derived"` |
| Sample-size projection | `sample_size.R` |
| Exploratory: pooled summary; signalling questions; by publication year vs training cut-off | `run_analysis.R` (`"exploratory_pooled"`, `signalling_agreement`, `by_cutoff` table) |
| Processing time and API cost per study | `time_cost.R` |
| Review sample (6 studies per instrument) and extraction sample (6 other studies per instrument), drawn at random from all studies before the runs; the drawn samples are in `config/samples.csv` | `samples.R` (`draw_samples`) |
| Human-reference agreement on the review sample: each reviewer vs reference, reviewer vs reviewer, models on the same studies | `human_reference.R` |
| NOS reviewer choices; ROBINS confounding-domain lists | `nos_choices.R`; `confounders.R` |
| Two arms (main: top tier; second: lower-cost tier), compared descriptively | `arm` column in every result |
| Models and reasoning settings | `config/models.yaml` |

## What has been checked

- κ, AC1/AC2 and Brennan–Prediger give the same values as irrCAC 1.4, to 1e-9. This is checked for the formulas and end to end: the reported primary estimates equal irrCAC computed on the same pairs, for all five instruments. ICC(A,1) gives the same values as `irr::icc`.
- The overall rules give the same results as the dataset's `overall_calculated` rules.
- RoB 2 and ROBINS-E algorithm code: all 248 paths, listed by `algorithm_paths.R`, were checked by hand against the official figures (RoB 2 cribsheet; ROBINS-E 2024 full version).
- The full analysis runs on a simulated benchmark (`tests/testthat/helper-simulate.R`), with every analysis above present.

## How to try it

From the repository root, in R:

```r
testthat::test_dir("tests/testthat")   # offline; nothing is sent to any model

for (f in c(list.files("R", pattern = "\\.R$", full.names = TRUE), list.files("parse", pattern = "\\.R$", full.names = TRUE),
            list.files("analysis", pattern = "\\.R$", full.names = TRUE))) source(f)
source("tests/testthat/helper-simulate.R")
d <- tempfile(); dir.create(d)
tabs <- simulate_benchmark(d, seed = 3)        # simulated reference and model ratings
s <- ANALYSIS_SETTINGS; s$B <- 200            # fewer replicates for a quick look
out <- run_analysis(d, tabs, out_dir = file.path(d, "results"), settings = s)
head(out$agreement)
```

The simulated ratings are random. They test that the code runs and is labelled correctly; the numbers mean nothing. With 5,000 replicates and six models, a full run takes about an hour (estimated from a 20-replicate run of 13 seconds).
