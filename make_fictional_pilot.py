"""Create three private, fictional pilot configs. Never makes requests."""
import json
from pathlib import Path
import sys
from aes_inference import ROOT, TASKS, private_path


def prepare(destination):
    dest = private_path(destination)
    dest.mkdir(mode=0o700, parents=True, exist_ok=True)
    bundle = {"fictional_pilot": True,
        "tasks": {t: {"question": "虚构练习：今天你有什么感受？", "verified_original": True,
                       "source": "fictional pilot only; not the AES survey"} for t in TASKS},
        "records": [{"ID": "fictional-1", "split": "train",
                     "responses": {t: "今天我读了书，心情平静。" for t in TASKS}}]}
    files = {"fictional_bundle.json": bundle}
    for model in ("deepseek", "jev", "qwen"):
        c = json.loads((ROOT / "config" / f"{model}.example.json").read_text())
        c.update(input_bundle=str(dest / "fictional_bundle.json"), output_root=str(dest / "runs"))
        files[f"{model}.json"] = c
    for name in files:
        if (dest / name).exists():
            raise ValueError("Pilot files already exist; use a new directory")
    for name, value in files.items():
        with (dest / name).open("x") as output:
            json.dump(value, output, ensure_ascii=False, indent=2)
        (dest / name).chmod(0o600)


if __name__ == "__main__":
    prepare(sys.argv[1])
    print("Fictional pilot files created; approval remains disabled. No requests made.")
