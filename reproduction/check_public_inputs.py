"""Check public inputs and inactive examples without running any analyses."""
import csv
import hashlib
import json
import math
from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT))
from reproduction.tables import table_rows


def records(path):
    with path.open(newline="", encoding="utf-8") as file:
        return list(csv.DictReader(file))


def verify():
    results = ROOT / "results"
    for row in records(results / "provenance.csv"):
        path = ROOT / row["path"]
        assert path.resolve().is_relative_to(ROOT) and path.is_file(), path
        assert hashlib.sha256(path.read_bytes()).hexdigest() == row["sha256"], path

    synthetic = ROOT / "data" / "synthetic"
    closed = [f"q{i}p" for i in range(1, 21) if i != 16]
    candidates = [task + suffix for task in ("E", *(f"SC{i}" for i in range(1, 13))) for suffix in "abcd"]
    ids = set()
    for split, size in (("train", 1955), ("test", 976)):
        rows = records(synthetic / f"{split}.csv")
        split_ids = {int(r["ID"]) for r in rows}
        assert list(rows[0]) == ["ID", *closed, "true_theta"]
        assert len(rows) == len(split_ids) == size and not ids & split_ids
        assert all(1 <= key <= 3000 for key in split_ids)
        assert all(math.isfinite(float(r["true_theta"])) and all(r[k] in ("0", "1") for k in closed)
                   for r in rows)
        ids.update(split_ids)
    for name in ("jev", "deepseek", "qwen", "original_deepseek"):
        rows = records(synthetic / f"scores_{name}.csv")
        assert list(rows[0]) == ["ID", *candidates]
        assert len(rows) == len(ids) and {int(r["ID"]) for r in rows} == ids
        assert all(not r[k] or r[k] == "NA" or float(r[k]) in range(1, 6)
                   for r in rows for k in candidates)

    conditions = records(results / "conditions.csv")
    assert len(conditions) == len({row["key"] for row in conditions}) == 17
    for row in conditions:
        expected = ("1955", "976", "976") if row["dataset"] == "Synthetic" else ("461", "231", "230")
        assert (row["training_n"], row["held_out_n"], row["outcome_n"]) == expected

    tables = results / "tables"
    layout = json.loads((tables / "layout.json").read_text(encoding="utf-8"))
    assert len(layout) == 11
    for table in layout:
        for panel in table["panels"]:
            rows = table_rows(panel, tables)
            assert rows and all(len(row) == len(panel["headers"]) for row in rows)
    for path in (ROOT / "config").glob("*.example.json"):
        config = json.loads(path.read_text(encoding="utf-8"))
        assert config["approved_for_private_data"] is False and not config["approval_reference"]
        for key in ("input_bundle", "output_root", "translation_source", "authorization_file"):
            if key in config:
                assert not Path(config[key]).is_absolute(), (path, key)
    print("Publication checksums, cohorts, score schemas, table references and inactive configs passed.")


if __name__ == "__main__":
    verify()
