"""Mock-only tests: fictional Mandarin; no real participant inputs or networking."""
import copy
import csv
import json
from pathlib import Path
import tempfile
import unittest
import urllib.error
from unittest.mock import patch

import aes_inference as aes


def config(root):
    c = json.loads((aes.ROOT / 'config/openrouter.example.json').read_text())
    c.update(output_root=str(root), model='fictional/model', run_id='test')
    return c


def bundle():
    return {'tasks': {t: {'question': '虚构练习题：今天的感受', 'verified_original': True,
                         'source': 'fictional test'} for t in aes.TASKS},
            'records': [{'ID': 'fictional-1', 'split': 'test',
                         'responses': {t: '我今天读了一本书。' for t in aes.TASKS}}]}


class ScoringTests(unittest.TestCase):
    def test_strict_score_validation(self):
        for structured, values in [(False, ['0', '6', '3.0', 'score: 3', '3 extra']),
                                   (True, ['{"score":true}', '{"score":3.0}', '{"score":6}', '{"score":3,"extra":1}'])]:
            for value in values:
                with self.assertRaises(aes.InferenceError): aes.parse_score(value, structured)
        self.assertEqual(aes.parse_score('{"score":3}', True), 3)
        self.assertEqual(aes.parse_score(' 3\n', False), 3)

    def test_network_requires_explicit_approval(self):
        with tempfile.TemporaryDirectory() as d, patch('urllib.request.urlopen') as net:
            c = config(d)
            with self.assertRaises(aes.InferenceError): aes.OpenRouterClient(c, lambda x: None)
            with self.assertRaises(aes.InferenceError): aes.OpenRouterClient(c, lambda x: None, allow_api=True)
            net.assert_not_called()

    def test_routing_policy(self):
        with tempfile.TemporaryDirectory() as d:
            c = config(d); c['provider']['allow_fallbacks'] = True
            with self.assertRaises(aes.InferenceError): aes.validate_config(c)
            with self.assertRaises(aes.InferenceError): aes.private_path(aes.ROOT / 'private.json')

    def test_translation_resume_identity_and_export(self):
        with tempfile.TemporaryDirectory() as d:
            c = config(d); c['mode'] = 'translate_then_score'
            calls = []
            def mock(payload, key, timeout):
                calls.append(payload)
                return {'model': c['model'], 'provider': 'fictional', 'id': 'mock',
                        'usage': {'cost': 0.001, 'total_tokens': 12},
                        'choices': [{'finish_reason': 'stop', 'message': {
                            'content': '{"score":3}' if 'response_format' in payload else 'A fictional translation.'}}]}
            r = aes.Run(c, bundle(), transport=mock); r.execute(); path = r.path; r.close()
            self.assertEqual(len(calls), 13 + 13 + 52)
            self.assertTrue(all(p['model'] == c['model'] for p in calls))
            self.assertTrue(all(p['provider'] == c['provider'] for p in calls))
            self.assertTrue(all('fictional-1' not in json.dumps(p) for p in calls))
            r = aes.Run(c, bundle(), transport=mock); r.execute(); r.close()
            self.assertEqual(len(calls), 78)
            self.assertIn('SC12d', (path / 'scores.csv').read_text())
            changed = copy.deepcopy(c); changed['parameters']['temperature'] = .1
            with self.assertRaises(aes.InferenceError): aes.Run(changed, bundle(), transport=mock)

    def test_completed_translations_survive_score_failure(self):
        with tempfile.TemporaryDirectory() as d:
            c = config(d); c['mode'] = 'translate_then_score'
            calls = []
            def mock(payload, key, timeout):
                is_score = 'response_format' in payload; calls.append(is_score)
                return {'choices': [{'finish_reason': 'stop', 'message': {
                    'content': 'not a score' if is_score else 'Fictional English.'}}]}
            r = aes.Run(c, bundle(), transport=mock)
            with self.assertRaises(aes.InferenceError): r.execute()
            r.close()
            count = calls.count(False)
            r = aes.Run(c, bundle(), transport=mock)
            with self.assertRaises(aes.InferenceError): r.execute()
            r.close()
            self.assertEqual(calls.count(False), count)

    def test_failed_question_and_response_are_missing_after_one_attempt(self):
        with tempfile.TemporaryDirectory() as d:
            c = config(d)
            c.update(mode="translate_then_score", budget_usd=2, attempts=5)
            b = bundle()
            b["tasks"]["SC1"]["question"] = "虚构失败题目"
            b["records"][0]["responses"]["E"] = "虚构失败回答"
            attempted_material = []

            def mock(payload, key, timeout):
                prompt = payload["messages"][0]["content"]
                if "response_format" in payload:
                    content = '{"score":3}'
                else:
                    material = json.loads(prompt.split("\n", 1)[1])["material"]
                    attempted_material.append(material)
                    if material == "虚构失败题目":
                        raise urllib.error.HTTPError("secret", 429, "mock", {}, None)
                    if material == "虚构失败回答":
                        return {"choices": [{"finish_reason": "length", "message": {"content": "Partial."}}]}
                    content = "Fictional English."
                return {"choices": [{"finish_reason": "stop", "message": {"content": content}}]}

            r = aes.Run(c, b, transport=mock)
            r.execute()
            with (r.path / "scores.csv").open(newline="") as f:
                row = next(csv.DictReader(f))
            self.assertEqual({k for k, v in row.items() if v == ""},
                             {task + suffix for task in ("E", "SC1") for suffix in aes.RUBRICS})
            self.assertEqual(row["SC2a"], "3")
            self.assertEqual(attempted_material.count("虚构失败题目"), 1)
            self.assertEqual(attempted_material.count("虚构失败回答"), 1)
            self.assertEqual(len(attempted_material), 25)
            # Simulate a stop after the failure was logged but before its missing stage was saved.
            r.db.execute("DELETE FROM stages WHERE status='missing'")
            r.db.commit()
            r.close()
            r = aes.Run(c, b, transport=mock)
            r.execute()
            self.assertEqual(len(attempted_material), 25)
            self.assertEqual(r.db.execute("SELECT count(*) FROM stages WHERE status='missing'").fetchone()[0], 2)
            r.close()

    def test_translation_routing_failure_still_stops(self):
        with tempfile.TemporaryDirectory() as d:
            c = config(d)
            def mock(payload, key, timeout):
                return {"choices": [{"finish_reason": "stop", "message": {"content": "Fictional English."}}]}
            r = aes.Run(c, bundle(), transport=mock)
            def reject(metadata):
                if metadata["status"] == "received":
                    raise aes.InferenceError("Unexpected serving provider")
            r.client.ledger = reject
            with self.assertRaisesRegex(aes.InferenceError, "Unexpected serving provider"):
                r.translate("response:fictional-1:E", "虚构")
            self.assertEqual(r.db.execute("SELECT status FROM stages").fetchone()[0], "error")
            r.close()

    def test_transient_retry_and_redacted_errors(self):
        with tempfile.TemporaryDirectory() as d:
            attempts = []; logs = []
            def mock(payload, key, timeout):
                attempts.append(1)
                raise urllib.error.HTTPError('secret', 429, 'sensitive response', {}, None)
            client = aes.OpenRouterClient(config(d), logs.append, transport=mock, sleep=lambda _: None)
            with self.assertRaisesRegex(aes.InferenceError, 'Request failed') as error:
                client.complete('fictional content', 'score')
            self.assertNotIn('sensitive', str(error.exception))
            self.assertEqual(len(attempts), 3); self.assertEqual(len(logs), 3)

    def test_direct_raw_integer_and_missing_inputs(self):
        with tempfile.TemporaryDirectory() as d:
            c = config(d); c['structured_scores'] = False; b = bundle()
            b['records'][0]['responses']['E'] = None
            calls = []
            def mock(payload, key, timeout):
                calls.append(payload)
                return {'choices': [{'finish_reason': 'stop', 'message': {'content': '4'}}]}
            r = aes.Run(c, b, transport=mock); r.execute(); r.close()
            self.assertEqual(len(calls), 48)
            self.assertTrue(all('我今天读了一本书。' in p['messages'][0]['content'] for p in calls))


if __name__ == '__main__':
    unittest.main()
