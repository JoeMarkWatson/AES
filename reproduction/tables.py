"""Render manuscript tables from the frozen full-precision publication CSVs."""

import argparse
import csv
from decimal import Decimal
import html
import json
from pathlib import Path


def format_value(value, style="text"):
    if not value:
        return "—"
    if style == "text":
        return value
    if style == "boolean":
        return {"TRUE": "Yes", "FALSE": "No", "": "—"}[value]
    if style == "count":
        return f"{int(value):,}"
    if style == "p":
        return f"{float(value):.3g}"
    if style.startswith("pct"):
        return f"{float(value) * 100:.{style[-1]}f}"
    if style.startswith("signed"):
        return f"{float(value):+.{style[-1]}f}" if Decimal(value) else f"{0:.{style[-1]}f}"
    number = float(value)
    formatted = f"{number:.{style}f}"
    return f"{number:.2g}" if number and not float(formatted) else formatted


def table_rows(panel, directory):
    with (directory / panel["file"]).open(encoding="utf-8", newline="") as file:
        records = list(csv.DictReader(file))
    if panel.get("task_matrix"):
        matrix = {}
        for record in records:
            row = matrix.setdefault(record["task"], {})
            winning = record["winning_rubric"]
            gain = format_value(record["selection_gain_per_training_person"], "4")
            top = format_value(record["retained_top5"], "boolean")
            row[record["model"]] = f"{winning} / {gain} / {top}" if winning else "—"
        return [[task, *(row[model] for model in panel["headers"][1:])] for task, row in matrix.items()]
    rows = []
    for record in records:
        if panel.get("paired") and record["Bank"] == "Baseline":
            continue
        row = []
        for field, style in panel["columns"]:
            if panel.get("paired") and field not in ("Bank", "Pipeline"):
                row.append(" / ".join(format_value(record[prefix + field], style)
                                      for prefix in ("reference_", "comparison_")))
            else:
                row.append(format_value(record[field], style))
        rows.append(row)
    return rows


def render(directory, output):
    specification = json.loads((directory / "layout.json").read_text(encoding="utf-8"))
    esc = html.escape
    with output.open("x", encoding="utf-8") as f:
        f.write("""<!doctype html><meta charset="utf-8"><title>IDS manuscript tables</title>
<style>
body{font:15px Arial,sans-serif;margin:2rem}table{border-collapse:collapse;width:100%;margin:1rem 0}
th,td{padding:.42em .6em;text-align:left;vertical-align:top}
thead{border-top:2px solid;border-bottom:1px solid}table{border-bottom:2px solid}
.note{font-size:.92em}section{margin-bottom:2rem}tr{break-inside:avoid}
@media print{section+section{break-before:page}}
</style>
""")
        for table in specification:
            f.write(f"<section><h2>{esc(table['caption'])}</h2>\n")
            for panel in table["panels"]:
                if panel["label"]:
                    f.write(f"<h3>{esc(panel['label'])}</h3>\n")
                f.write("<table><thead><tr>")
                f.write("".join(f"<th scope='col'>{esc(value)}</th>" for value in panel["headers"]))
                f.write("</tr></thead><tbody>\n")
                for row in table_rows(panel, directory):
                    f.write("<tr>" + "".join(f"<td>{esc(value)}</td>" for value in row) + "</tr>\n")
                f.write("</tbody></table>\n")
            f.write(f"<p class='note'><strong>Note.</strong> {esc(table['note'])}</p></section>\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("data", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    render(args.data, args.output)
