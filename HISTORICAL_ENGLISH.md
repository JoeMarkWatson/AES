# Original English scoring approaches

The corrected human comparison uses archived `gpt-4o-mini` translations and `deepseek-chat` scores on the established 461/231 split. The archived translation code requested temperature 0. The original scorer requested temperature 0, seed 123 and a five-token cap. Alias resolution, server defaults and exact model snapshots were not recoverable. Use the archived, authorised scores rather than rescoring for the definitive comparison.

The original synthetic comparison uses historical DeepSeek scores. The archived scorer requested the `deepseek-chat` alias through the then-current DeepSeek v3.1 Terminus service. Its historical endpoint expired on 15 October 2025. The offline [numeric scores](data/synthetic/scores_original_deepseek.csv) preserve the retained values. The corrected comparison calibrates on screened synthetic training rows only and evaluates the screened held-out cohort.

[Historical translation](translate_real_statements.R), [human scoring](score_qualDS.py), and [synthetic scoring](score_qualDS_SYNTH.py) document the original implementations. They use privately supplied inputs, may make paid requests, and are not part of the offline reproduction path. The translated robustness routes used in the revision are separate from these original approaches. [Revision routes](TRANSLATION_RUNS.md)
