"""Prepare the archived synthetic English texts and three inactive OpenRouter configs."""

import argparse
import csv
import hashlib
import json
import math
import os
from pathlib import Path

from aes_inference import ROOT, RUBRICS, TASKS, InferenceError, load_bundle, private_path, validate_config


SHORT_QUESTIONS = dict(zip(TASKS, (
    "My saddest experience",
    "Over the past week, I...",
    "My parents don’t know that I...",
    "On most days, my mood...",
    "When I stand by the window, I...",
    "I actually...",
    "My family...",
    "At night, I often...",
    "Recently, I plan to...",
    "I should...",
    "Recently, my body...",
    "The knife on the table can...",
    "Next week, I plan to...",
)))
CLOSED = [f"q{i}p" for i in (*range(1, 16), *range(17, 21))]
MODELS = {
    "deepseek": ("deepseek/deepseek-v4.1-flash-1017", 5),
    "qwen": ("qwen/qwen3.8-27b", 10),
    "jev": ("typesafe/jev-1.14", 5),
}


def rows_by_id(path):
    with path.open(encoding="utf-8", newline="") as source:
        rows = list(csv.DictReader(source))
    keyed = {r["ID"]: r for r in rows}
    if len(rows) != len(keyed):
        raise InferenceError("Duplicate synthetic ID")
    return keyed


def write(path, value):
    with path.open("x", encoding="utf-8") as stream:
        json.dump(value, stream, ensure_ascii=False, indent=2)


def prepare(destination):
    out = private_path(destination)
    source = ROOT / "output"
    paths = {
        "texts": source / "synth_qual_resps_d2.csv",
        "train": source / "synth_resps_train_d2UPDATED.csv",
        "test": source / "synth_resps_test_d2UPDATED.csv",
        "legacy": source / "scored_essays" / "DS_sentsOutput_SYNTH_d2.csv",
    }
    text, train, test, legacy = (rows_by_id(p) for p in paths.values())
    cohort = {str(i) for i in range(1, 3001)}
    if (len(train) != 2000 or len(test) != 1000 or train.keys() & test.keys()
            or train.keys() | test.keys() != cohort or text.keys() != cohort or legacy.keys() != cohort):
        raise InferenceError("Synthetic inputs do not match the archived partition")
    for member, row in (train | test).items():
        if (any(row[q] not in ("0", "1") or row[q] != legacy[member][q] for q in CLOSED)
                or not math.isfinite(float(row["true_theta"]))
                or not math.isclose(float(row["true_theta"]), float(legacy[member]["true_theta"]),
                                    rel_tol=1e-12, abs_tol=1e-14)):
            raise InferenceError("Closed responses or true theta differ from the scored archive")
        if member in train and not math.isfinite(float(row["theta_hat"])):
            raise InferenceError("Saved training theta estimates are incomplete")
        if any(not text[member][q].strip() or text[member][q] != legacy[member][q] for q in TASKS):
            raise InferenceError("Qualitative data are incomplete or differ from the scored archive")

    tasks = {}
    for task, short in SHORT_QUESTIONS.items():
        kind = "the essay title" if task == "E" else "the sentence completion prompt"
        tasks[task] = {"question": f'{kind}: "{short}"', "short_question": short,
                       "verified_original": True, "source": "score_qualDS_SYNTH.py"}
    bundle = {
        "data_scope": "synthetic",
        "tasks": tasks,
        "records": [
            {"ID": id_, "split": "train" if id_ in train else "test",
             "responses": {task: text[id_][task] for task in TASKS}}
            for id_ in sorted(cohort, key=int)
        ],
        "source_hashes": {n: hashlib.sha256(p.read_bytes()).hexdigest() for n, p in paths.items()},
    }
    out.mkdir(mode=0o700)
    write(out / "synthetic_english_bundle.json", bundle)
    load_bundle(out / "synthetic_english_bundle.json")
    bundle_sha = hashlib.sha256((out / "synthetic_english_bundle.json").read_bytes()).hexdigest()
    for name, (model, cap) in MODELS.items():
        config = json.loads((ROOT / "config" / f"{name}.example.json").read_text())
        if config["model"] != model:
            raise InferenceError("Unexpected model in the direct configuration")
        config.update(data_scope="synthetic", prompt_version="historical_d2_synthetic_english_v1",
                      run_id="synthetic_english_v1", input_bundle=str(out / "synthetic_english_bundle.json"),
                      input_bundle_sha256=bundle_sha,
                      output_root=str(out / "runs"), approved_for_private_data=False,
                      approval_reference="", concurrency=4, request_reserve_usd=0.02,
                      min_request_interval=0.05, budget_usd=cap)
        validate_config(config)
        write(out / f"{name}.json", config)
    print("Prepared 3 inactive configurations for 3,000 respondents and 39,000 archived texts.")
    print(f"Expected {len(cohort) * len(TASKS) * len(RUBRICS):,} score requests per model.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output_directory", type=Path)
    args = parser.parse_args()
    os.umask(0o077)
    prepare(args.output_directory)


if __name__ == "__main__":
    main()
