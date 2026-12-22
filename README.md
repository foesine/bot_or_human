# Bot or Human?

This repository contains a proof-of-concept workflow for generating automated survey responses and classifying completed interviews as **bot** or **human**.

## Repository structure

| Path | Contents |
| --- | --- |
| [`bots/SurvB_foesine.py`](bots/SurvB_foesine.py) | Original Python survey bot. |
| [`bots/SurvB_foesine_v2.py`](bots/SurvB_foesine_v2.py) | Revised Python survey bot, with schooling assigned through the persona and response-time targets calculated in Python. |
| [`bots/survey_bot_runs.csv`](bots/survey_bot_runs.csv) and [`bots/survey_bot_v2_runs.csv`](bots/survey_bot_v2_runs.csv) | Run-level summaries for the original and revised bot versions. |
| [`analysis/survey_bot_classification.R`](analysis/survey_bot_classification.R) | Data preparation, descriptive analysis, model fitting, benchmarks, robustness checks, and plotting. |
| [`analysis/bots_og/`](analysis/bots_og) and [`analysis/bots_revised/`](analysis/bots_revised) | Cohort-specific tables and plots, with separate `logistic/` and `xgboost/` folders. |
| [`analysis/bot_comparison/`](analysis/bot_comparison) | Cross-cohort performance tables, sensitivity checks, and response concentration results. |

## Data and logs

The analysis compares **258 completed interviews from each bot version** with the same **2,363 human interviews**. The script selects the revised sample before splitting the data, drawing 258 completed interviews without replacement using seed `20261216`.

The public CSV files summarize all logged runs for each bot version, including completed interviews and breakoffs. The detailed JSONL logs record how the bots selected their answers, including direct choices, weighted draws when used, realized answers, and page timings. Because of their size, the JSONL files are available upon request. They cover 250 of the 258 analyzed original interviews and all 258 analyzed revised interviews. The first eight original interviews took place on 12 October 2026, before script logging began on 13 October.

The classifiers use survey-platform records for all completed interviews in the analysis. The underlying survey responses and raw page-level paradata are restricted to protect respondents’ privacy. The public code, tables, and figures document the workflow and reported results. Refitting the models requires authorized access to the original survey and paradata exports.

## Bot generation

Both scripts use `qwen2.5:7b` through local [Ollama](https://ollama.com/) and interact with the survey through Selenium. Python handles fixed persona answers. For other items, the model can select an answer directly or return plausibility weights for Python to sample from. The original implementation uses model-suggested response times with programmed adjustments. The revised implementation assigns schooling from gross sample proportions and calculates timing targets in Python, accounting for time spent waiting for the model.

### Responsible use

Run the scripts only on surveys you are authorized to test. Replace `SURVEY_URL` with an approved test or development survey before execution. Do not use the scripts to interfere with live data collection, submit unauthorized responses, or claim incentives.

### Running the scripts

You need Python 3, Google Chrome or Chromium with a working Selenium WebDriver, and a running local Ollama instance. Install the dependencies and obtain the model.

```bash
python -m pip install requests selenium
ollama pull qwen2.5:7b
```

From `bots/`, use the command for the version you want to test after configuring its survey URL.

```bash
python -c "from SurvB_foesine import run_bot; run_bot(1)"
python -c "from SurvB_foesine_v2 import run_bot; run_bot(1)"
```

## Classification analysis

The main analysis fits both classifiers with three predictor sets.

| Specification | Predictors |
| --- | --- |
| All response times | Survey answers and all eligible page-level response times. |
| Without persona response times | Survey answers and eligible response times, excluding those for age, gender, federal state, and schooling. |
| Answers only | Survey answers. |

An additional **Attitudes only** specification uses job-orientation and trust items. The analysis also compares rule-based benchmarks and checks sensitivity to excluding selected predictors.

The primary evaluation uses an 80/20 split stratified by respondent type with seed `123`. Preprocessing and model tuning use training data. The robustness analysis repeats the split for seeds `1:50` and retains 100%, 50%, 20%, or 10% of the bot interviews assigned to training. The script caches fitted runs and reports accuracy, bot precision, bot recall, specificity, F1, ROC AUC, and PR AUC.

### Running the R analysis with authorized data access

The [session information](analysis/bots_revised/xgboost/sessionInfo.txt) records the R version and package versions used for the analysis. The script’s package checks include `data.table`, `stringi`, `recipes`, `xgboost`, `glmnet`, `pROC`, and `PRROC`, plus `ggplot2`, `scales`, and `knitr` for the relevant outputs. The optional JSONL audit uses `jsonlite`. The automatic package installer is configured for the IAB environment. Install the required packages in advance when working outside that environment.

At the top of the analysis script, set `data_path` and `og_archive` to the authorized input locations and `results_root` to a writable output directory. Set `bot_source <- "both"` and `classifier <- "both"` to fit both classifiers for both bot cohorts. Run the script from the repository root.

```bash
Rscript analysis/survey_bot_classification.R
```

## Finding the results

| File in [`analysis/bot_comparison/`](analysis/bot_comparison) | Contents |
| --- | --- |
| [`both_both_primary.csv`](analysis/bot_comparison/both_both_primary.csv) | Main test-set performance. |
| [`both_benchmarks.csv`](analysis/bot_comparison/both_benchmarks.csv) | Rule-based benchmark results. |
| [`both_both_robustness.csv`](analysis/bot_comparison/both_both_robustness.csv) | Summaries across train–test splits and bot training-sample sizes. |
| [`both_both_orient4_orient6_sensitivity.csv`](analysis/bot_comparison/both_both_orient4_orient6_sensitivity.csv) | Sensitivity to jointly excluding `ORIENT_4` and `ORIENT_6`. |
| [`both_both_primary_specificity.csv`](analysis/bot_comparison/both_both_primary_specificity.csv) and [`both_both_projected_precision.csv`](analysis/bot_comparison/both_both_projected_precision.csv) | Test-set specificity and projected precision under different bot prevalence assumptions. |
| [`both_concentration.csv`](analysis/bot_comparison/both_concentration.csv) | Most common answers and their shares by respondent group and item. |

The cohort-specific model folders contain the detailed metrics and plots, including confusion matrices, XGBoost feature importance or logistic coefficients, and repeated-split results.

## Citation

> Fössing, Emma. 2026. *Survey Bot Classification Using Closed-Ended Answers and Response Times.*

## License

The repository currently has no license file.

## License

No license is currently included. Unless a license is added, the repository remains subject to the default copyright restrictions that apply to published source code.
