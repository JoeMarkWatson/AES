# Independent privacy and reproducibility audit

This checkout is a local release candidate. Complete the independent review and record explicit approval before publishing any branch, tag or file.

## Privacy and history

- [ ] Inspect the exact tree proposed for release, including LFS pointers, symbolic links, ignored files, example configs, archives and build outputs. Use [publication_inventory.csv](publication_inventory.csv) for the candidate files. Confirm that synthetic identifiers are artificial and human results are aggregate.
- [ ] Verify that free text, prompts containing real examples, workbook exports, score ledgers, translations and person-level trajectories are excluded. Human fitted objects can embed their training responses. Review any release of a serialized model separately.
- [ ] Review all Git history and tags before choosing a release strategy. Earlier commits contain output/synth_qual_resps_d2.csv, whose generator received human writing examples. The scope of older per-person exports, including output/gpt_mfr_train_scores.csv, output/gpt_mfr_test_scores.csv and output/t_p_s_s/model_scores.txt, needs confirmation. Historical scripts also contain workstation paths. Working-tree removals leave these objects in history. Assess any existing remote separately.
- [ ] Run an independent history-wide secret scan with high-entropy and context checks. A local pass over the refs found no credentials matching the common literal-key patterns checked. This does not clear history, remote refs or provider records.
- [ ] Confirm consent, permissions and redistribution terms for synthetic numeric scores, prompts and survey wording. Verify the approved Figure 1 export and resolve licensing and citation before release.

## Reproducibility

- [ ] Build a clean release checkout without access to the private archive. Verify that the README works there and all cited release inputs are present.
- [ ] Run the public input check, Python mocks and R condition fixture. Compare installed packages with the reference versions.
- [ ] Render the five data-driven figures and 11 tables. Compare data, labels, rounding and legend order with the approved manuscript assets.
- [ ] With authorisation, rerun the four cleaned synthetic fits and CAT from the public numeric inputs. Compare the anchor parameters, bank memberships, trajectories, information equivalence and retained contrasts against the definitive results.
- [ ] In a restricted environment, verify the human authorised-input workflow, original English scoring path and repeatability pairings. Confirm that private outputs stay in restricted storage.
- [ ] Review and approve manuscript/repository correspondence, figure numbering, provenance and limitations. Record explicit approval before transmission.

## Local preparation checks

The isolated candidate passed all 25 Python mock tests and the R condition fixture. The four synthetic input adapters accepted the frozen cohort and score schemas using placeholder anchor files. No fitted-model evaluation was run. The five PNGs regenerated from aggregate data matched the approved originals byte for byte in the reference environment. All 11 HTML tables use the approved captions, notes and display cells, checked against the approved previews. Reported values continue to come from the frozen results.

The public synthetic adapter reads the already-screened numeric files. It replaces the original batch paths, checkpoint validations and runtime exclusion join with frozen cohort inputs and checksums. The rerun reconstructs the cleaned anchor with the recorded settings and checks its coefficients before fitting any augmented models. Changes to historical generation and scoring entry points concern local paths, environment credentials, output locations and log redaction. The fitting, selection, CAT and accuracy-test implementations used by the definitive results were preserved.

Checks on the accessible Git refs covered 72 commits and 212 unique blobs. The preserved local history scan is a triage record. The two original scoring approaches remain reproducible from their frozen scores where access is permitted. Exact requests to historical provider endpoints and source text regeneration remain outside the supported offline workflow.

## Human exclusion input

Keep the two authorised exclusion IDs in the private CSV supplied via `AES_HUMAN_EXCLUSIONS`. Verify that the release contains the loader and fictional fixture only. Assess the identifiers already present in the public ancestry separately from the corrected candidate.
