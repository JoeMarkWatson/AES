# Revision scoring and translation routes

| Scorer | Model identifier | Serving route and score format |
| --- | --- | --- |
| Jev | `typesafe/jev-1.14` | TypeSafe Decisions, five category choices |
| DeepSeek | `deepseek/deepseek-v4.1-flash-1017` | DeepInfra FP8 chat, structured JSON integer |
| Qwen | `qwen/qwen3.8-27b` | DeepInfra FP8 chat, structured JSON integer |

Chat scores requested temperature 0, reasoning disabled and 128 maximum tokens. Jev used the Decisions interface without the chat sampling options. Configurations pin the provider route with fallback off and data collection denied. Direct human scoring used the original Mandarin text. Direct synthetic scoring used the archived English corpus. Direct batches used three scoring attempts, and translated batches used five.

The robustness pairs compare DeepSeek scoring Mandarin with DeepSeek translating and scoring English, Qwen scoring Mandarin with Qwen translating and scoring English, and Jev scoring Mandarin with Jev scoring the same English translations as the Qwen route. Translation requested a 4,096-token cap. The usable translations for this batch were recovered from first responses. The final runner uses one attempt per translation, retaining missing values when no usable translation is available. Jev reuses the completed Qwen translations. Independent repeats use separate run IDs, and are paired with initial scores only where both values are present. See Tables S3–S4 for the comparative evidence.

For authorised work, prepare a private Mandarin bundle with [the offline helper](prepare_mandarin_bundle.R), supplying the verified original essay prompt file and an external output path. The helper reads the authorised workbooks and established private splits relative to the checkout. For each route, copy a matching full or translated configuration from [config](config) into the private workspace and set the input, output and any translation checkpoint paths. Use absolute paths or paths relative to the launcher’s working directory. All examples disable private-data approval. For approved execution the launcher reads `OPENROUTER_API_KEY` from the environment. Keep the completed scoring exports, request ledgers and checkpoints private.

Run the full and translated configurations with `python run_approved_scoring.py /path/to/private-config.json`. The smaller provider and generic examples show the basic configuration fields and omit full-run settings. Reusing authorised frozen scores for human CAT requires the separate private exclusion CSV described in the [README](README.md).
