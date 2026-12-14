import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import aes_inference as aes
from prepare_synthetic_scoring import SHORT_QUESTIONS
from run_approved_scoring import execute
from test_aes_inference import bundle, config


class SyntheticScoringTests(unittest.TestCase):
    def test_synthetic_direct_prompt_and_output_mapping(self):
        for mode in ("chat", "decisions"):
            with self.subTest(api=mode), tempfile.TemporaryDirectory() as d:
                c = config(d)
                c.update(data_scope="synthetic", mode="direct", api=mode, structured_scores=True)
                if mode == "decisions":
                    c["parameters"] = {}
                b = bundle()
                b["data_scope"] = "synthetic"
                b["records"][0]["responses"] = {task: "I read a book." for task in aes.TASKS}
                for task, stem in SHORT_QUESTIONS.items():
                    prefix = "the essay title" if task == "E" else "the sentence completion prompt"
                    b["tasks"][task].update(question=f'{prefix}: "{stem}"', short_question=stem)
                seen = []

                def mock(payload, key, timeout):
                    seen.append(payload)
                    return {"choices": [{"finish_reason": "stop", "message": {"content": '{"score":3}'}}],
                            "answers": {"rating": {"type": "choice", "choice": "3"}}}

                with self.assertRaisesRegex(aes.InferenceError, "must match"):
                    aes.Run(c, bundle(), transport=mock)
                run = aes.Run(c, b, transport=mock)
                try:
                    run.execute()
                    self.assertEqual(len(seen), 52)
                    essay = seen[0]["state"] if mode == "decisions" else seen[0]["messages"][0]["content"]
                    self.assertIn('the essay title: "My saddest experience"',essay)
                    self.assertIn("American high school student",essay)
                    self.assertNotIn("directly in its original language",essay)
                    if mode == "decisions":
                        self.assertEqual(set(seen[0]["questions"]["rating"]["criteria"]),set("12345"))
                finally:
                    run.close()

    def test_synthetic_launcher_requires_approval_before_network(self):
        with tempfile.TemporaryDirectory() as d, patch("urllib.request.urlopen") as network:
            c = json.loads((aes.ROOT / "config" / "deepseek.example.json").read_text())
            c.update(data_scope="synthetic",concurrency=4,budget_usd=5)
            path=Path(d)/"config.json"
            path.write_text(json.dumps(c))
            with self.assertRaisesRegex(aes.InferenceError,"Explicit approval"):
                execute(path)
            fake_bundle = Path(d) / "bundle.json"
            fake_bundle.write_text("{}")
            c.update(approved_for_private_data=True, approval_reference="fictional test only",
                     input_bundle=str(fake_bundle), input_bundle_sha256="changed")
            path.write_text(json.dumps(c))
            with self.assertRaisesRegex(aes.InferenceError,"differs from offline preparation"):
                execute(path)
            network.assert_not_called()
