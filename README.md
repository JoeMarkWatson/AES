# Information-Determined Scoring (IDS)

IDS uses LLM-scored writing responses to augment a closed-ended psychometric assessment. Multiple rubrics generate candidate items. Candidates are calibrated against a fixed closed-item anchor, screened for eligibility and selected for information gain. The adaptive evaluation compares the closed-item Baseline with All Texts and Top 5. Jev direct scoring is the manuscript’s retrospective illustrative implementation. The human study supplies the primary empirical evidence and the cleaned synthetic study is a target-conditioned proof of concept.

## Set up

Use Python 3.12 or newer and R. The reference R environment was 4.6.2 with mirt 1.48 and catR 3.17. The [R package reference](reproduction/r-packages.csv) records versions. The installer obtains packages missing from the current library. Use a version-matched library for numerical comparisons.

```sh
python3 -m venv .venv
.venv/bin/python -m pip install -r requirements.txt
Rscript reproduction/install-r.R
```

Python’s standard library is enough to render the tables and verify the public inputs. Python dependencies in `requirements.txt` support offline scoring tests and the optional scoring and generation scripts.

## Repository contents

| Location | Contents |
| --- | --- |
| [data/synthetic](data/synthetic) | Frozen screened numeric synthetic inputs and baseline coefficients |
| [results](results) | Definitive aggregate publication data, condition metadata, provenance and figure captions |
| [reproduction](reproduction) | Offline figure and table renderers, cleaned synthetic runner and environment references |
| [config](config) and [prompts](prompts) | Inactive scoring examples, code-defined translation templates and scoring rubrics |
| Root analysis scripts and [tests](tests) | Scoring, generation, IRT selection, corrected CAT and offline checks |

## Render the reported figures and tables offline

Run from the repository root with a new output directory. The renderers use the frozen plotting coordinates and full-precision aggregate table inputs. They require no fitted human models, participant data or LLM requests.

```sh
mkdir ../ids-rendered
Rscript reproduction/figures.R results/figures ../ids-rendered
python3 reproduction/tables.py results/tables ../ids-rendered/tables.html
python3 reproduction/check_public_inputs.py
```

The figure renderer produces Figures 2–3 and three supplementary figures, including the stacked repeatability legend. The schematic Figure 1 is manually authored and awaits a confirmed final export. The table renderer produces editable HTML containing Tables 1–2 and S1–S9. It uses the approved wording, ordering and rounding. The canonical machine-readable tables remain in [results/tables](results/tables).

## Reproduce the cleaned synthetic analyses

The definitive split has 1,955 training and 976 held-out cases. The release inputs preserve the archived order and values of the 19 binary responses, generating traits and 52 numeric candidate scores after the same 69 exclusions in all four approaches. The included original DeepSeek scores support the corrected original English comparison. Synthetic prose is excluded because human examples were supplied during its generation.

To rerun one scoring condition from those inputs, use a new external directory whose parent exists. The runner fits the cleaned 2PL training anchor, checks it against the archived coefficients, calibrates and selects the text items, then runs corrected held-out CAT. It makes no scoring calls. Repeat with `deepseek`, `qwen` or `original_deepseek` and a different destination.

```sh
Rscript reproduction/synthetic.R jev ../ids-synthetic-jev
```

The archived generator scripts [closed items](gen_synth_closed.R) and [text](gen_synth_qual_responses.py) document how the source corpus was assembled. The closed generator requires the separately held original anchor. The historical text generator requires authorised examples and stems and would make paid API calls. Neither is needed to reproduce the results from the frozen numeric inputs. The original latent draw was not explicitly seeded and the texts used pooled training and held-out ranks. Screening removed identified explicit disclosures. The remaining corpus is still target-conditioned.

## Reproduce the human analyses with authorised inputs

Use a controlled private workspace and obtain the established 461/231 split, original survey materials, fixed closed-item training anchor, cohort reference, ideation outcomes and frozen score exports through the applicable data-access process. R² uses the 230 held-out cases with observed ideation. Keep respondent data, fitted objects and checkpoints private.

The scripts expect the following names relative to the checkout. In a separate private checkout, place the anchor in its ignored `output/` directory. The corrected workflows preserve existing training membership and verify score and model identity. Existing private run directories should be reused only for evaluation or replaced with fresh, explicitly named refit destinations.

| Private input | Expected location |
| --- | --- |
| Training and held-out closed responses | Sibling files `cdftlm_train_pur_d2UPDATED.csv` and `cdftlm_test_d2UPDATED.csv` |
| Archived cohort reference and ideation | Sibling files `cdft_trans4mini_essay_n_sents_d2.csv` and `ideation_df_TEMPd2.csv` |
| Authorised exclusion list | Set `AES_HUMAN_EXCLUSIONS` to the absolute path of a private CSV with one column named `ID` and one row for each of the two established exclusions. Obtain the exact list with the private cohort inputs. |
| Fixed 19-item human anchor | `output/fit_closed_d2_real.RData` |
| Direct, translated or independent-repeat scores | An external complete scoring run with its `scores.csv`, `manifest.json` and `status.json` |
| Archived original English scores | Sibling file `DS_sentsOutput_4prompts_incremental_d2.csv` |

Both human cohort preparation and CAT use the same exclusion CSV. Keep it outside the checkout or in the ignored `private_data/` directory. Set `AES_SCORE_RUN` to the absolute private scoring-run directory and use the same fresh `AES_FIT_RUN` label for fitting and evaluation. The historical human English path leaves `AES_SCORE_RUN` unset and requires a new `AES_FIT_RUN` label. For either route, direct CAT outputs to an external directory with `AES_CAT_OUTPUT_PARENT`.

```sh
Rscript est_LLMitems.R
Rscript test_script_DS.R
```

If new scoring is authorised, [the route notes](TRANSLATION_RUNS.md) describe input preparation, the three direct models, translated routes and independent repeats. The [historical scoring notes](HISTORICAL_ENGLISH.md) describe the two original English approaches. Offline reporting and synthetic reproduction use saved scores and bypass these API workflows.

## Corrections and limitations

The earlier CAT selector passed binary item coefficients to the graded response selector. The definitive implementation passes the 2PL coefficients in `a, b, g, u` order to `catR::nextItem(model = NULL)`, which uses dichotomous maximum Fisher information. The EAP scoring of the mixed 2PL/GRM response pattern is unchanged. Closed-item positions count only closed items and the precision threshold is measured at position 10. Earlier aggregate outputs are superseded. SE reductions and human validity comparisons are descriptive. Synthetic absolute-error ANOVAs and adjusted contrasts are retained.

Archived scoring evidence identifies requested models and routes. Provider checkpoints, numerical libraries and serving versions may differ or be unavailable. A new scoring run is not expected to recreate exact archived scores. The portable synthetic runner starts at the frozen numeric cohort and uses the definitive fitting settings. Reproduction of the full fit and CAT workflows is reserved for the independent audit. Results from these cohorts cannot establish universal model superiority.

## Verification and release review

```sh
python3 reproduction/check_public_inputs.py
.venv/bin/python -m unittest discover -s tests
Rscript tests/check_conditions.R
```

See [the publication inventory](docs/publication_inventory.csv) and [independent audit checklist](docs/release_audit.md). Candidate files must be reviewed alongside the proposed Git history before release.
