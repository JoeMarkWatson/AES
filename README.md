# AES · Information-Determined Scoring (IDS)

## Overview

IDS augments closed-ended psychometric assessments with items derived from free-text responses. Large language models (LLMs) score each writing response using multiple rubrics. Candidate items are calibrated against a fixed closed-item anchor and selected for their measurement information. The analyses compare a closed-item baseline with All Texts and Top 5 under held-out computerized adaptive testing (CAT).

## Repository contents

| Location | Contents |
| --- | --- |
| [data/synthetic](data/synthetic) | Synthetic numerical data, LLM scores, and baseline coefficients. |
| [results](results) | Aggregate results, plotting data, table inputs, and provenance |
| [reproduction](reproduction) | Figure and table renderers, synthetic analysis runner, and environment specifications |
| [config](config) and [prompts](prompts) | Scoring configuration examples and rubrics |
| [tests](tests) | Offline tests for scoring and analysis inputs |

## Installation

Use Python 3.12 or later. The reference R environment uses R 4.6.2, mirt 1.48, and catR 3.17. The [R package reference](reproduction/r-packages.csv) lists the package versions used. The installer installs missing packages. Use matching versions for numerical comparisons.

```sh
python3 -m venv .venv
.venv/bin/python -m pip install -r requirements.txt
Rscript reproduction/install-r.R
```

## Reproducing the figures and tables

Run from the repository root. The renderers create Figures 2–3, the three supplementary figures, and an HTML document containing Tables 1–2 and S1–S9. They use aggregate inputs and require neither restricted data nor LLM calls.

```sh
mkdir ../ids-rendered
Rscript reproduction/figures.R results/figures ../ids-rendered
python3 reproduction/tables.py results/tables ../ids-rendered/tables.html
```

## Reproducing the synthetic analyses

The [synthetic inputs](data/synthetic/README.md) contain 1,955 training and 976 held-out cases after screening. The runner calibrates the item bank, selects text-derived items, and evaluates CAT performance using saved LLM scores.

```sh
Rscript reproduction/synthetic.R jev ../ids-synthetic-jev
```

Repeat with `deepseek`, `qwen`, or `original_deepseek`, using a new directory outside the checkout for each run. Its parent directory must already exist.

## Reproducing the human analyses

The human participant data and fitted human models are not included in this repository. The following instructions are intended for researchers who already have authorised access to the restricted study data.

Use a private checkout and the established split of 461 training and 231 held-out cases. Convergent validity uses the 230 held-out cases with observed ideation.

| Restricted input | Location or setting |
| --- | --- |
| Training and held-out responses | Next to the checkout directory as `cdftlm_train_pur_d2UPDATED.csv` and `cdftlm_test_d2UPDATED.csv` |
| Cohort reference and ideation | Next to the checkout directory as `cdft_trans4mini_essay_n_sents_d2.csv` and `ideation_df_TEMPd2.csv` |
| Authorised exclusions | Absolute path in `AES_HUMAN_EXCLUSIONS` to a private CSV with one `ID` column and the two established exclusions. Store it outside the checkout or in the ignored `private_data/` directory. |
| Fixed 19-item human anchor | `output/fit_closed_d2_real.RData` |
| Direct, translated, or repeat scores | Absolute external run directory in `AES_SCORE_RUN`, with `scores.csv`, `manifest.json`, and `status.json` |
| Original English scores | Next to the checkout directory as `DS_sentsOutput_4prompts_incremental_d2.csv`. Unset `AES_SCORE_RUN` for this comparison. |

Set a fresh `AES_FIT_RUN` label for the refit and use the same label for evaluation. Set `AES_CAT_OUTPUT_PARENT` to a private directory outside the checkout.

```sh
Rscript est_LLMitems.R
Rscript test_script_DS.R
```

## LLM scoring

The [scoring and translation guide](TRANSLATION_RUNS.md) documents model identifiers, translation procedures, and inference settings. The [historical scoring notes](HISTORICAL_ENGLISH.md) describe the original English comparisons. The synthetic analyses use archived scores. Provider endpoints, model versions, and settings may change, so rescoring may yield different results.

## Running tests

These checks validate public inputs and run offline fixtures and mock scoring tests.

```sh
python3 reproduction/check_public_inputs.py
.venv/bin/python -m unittest discover -s tests
Rscript tests/check_conditions.R
```

## Citation

Watson, J., O’Connor, I., Chen, C.-W., Sun, L., Luo, F., & Stillwell, D. (2026). *Augmenting Rating-Scale Measures with Text-Derived Items Using the Information-Determined Scoring (IDS) Framework*. [arXiv preprint 2510.08663v3](https://arxiv.org/abs/2510.08663v3).
