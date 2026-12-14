"""Merge the historical numeric score chunks into one private score file."""
import argparse
from pathlib import Path

import pandas as pd


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("chunk_directory", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    files = sorted(args.chunk_directory.glob("chunk_*.csv"))
    if not files:
        parser.error("No historical score chunks found.")
    if args.output.resolve().is_relative_to(Path(__file__).resolve().parent):
        parser.error("Use output outside the repository.")
    data = pd.concat(map(pd.read_csv, files), ignore_index=True)
    if data["ID"].isna().any() or data["ID"].duplicated().any():
        parser.error("Chunk identifiers are missing or duplicated.")
    with args.output.open("x", encoding="utf-8", newline="") as output:
        data.to_csv(output, index=False)


if __name__ == "__main__":
    main()
