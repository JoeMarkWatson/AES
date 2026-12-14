import tempfile
import unittest
from unittest.mock import Mock
from urllib.error import HTTPError

from aes_inference import InferenceError, Run
from test_aes_inference import bundle, config


def completion(content, usage=None):
    return {"usage": usage, "choices": [{"finish_reason": "stop", "message": {"content": content}}]}


class UnknownCostTests(unittest.TestCase):
    def test_valid_outputs_checkpoint_with_unknown_cost(self):
        with tempfile.TemporaryDirectory() as directory:
            settings = config(directory)
            settings.update(budget_usd=.04, request_reserve_usd=.02)
            mock = Mock(side_effect=[completion('{"score":3}'), completion("Fictional translation", {"cost": "bad"})])
            run = Run(settings, bundle(), transport=mock)
            self.assertEqual(run.stage("score", lambda: run.client.complete("mock", "score", True)), '{"score":3}')
            self.assertEqual(run.translate("translation", "虚构"), "Fictional translation")
            self.assertEqual(run.db.execute("select cost,reserve from attempts").fetchall(), [(None,.02)] * 2)
            with self.assertRaisesRegex(InferenceError, "Budget exhausted"):
                run.translate("another", "虚构")
            run.close()
            run = Run(settings, bundle(), transport=mock)
            self.assertEqual(run.translate("translation", "虚构"), "Fictional translation")
            self.assertEqual(mock.call_count, 2)
            run.close()

    def test_invalid_outputs_retry_without_reusing_invalid_cache(self):
        with tempfile.TemporaryDirectory() as directory:
            settings = config(directory)
            settings.update(budget_usd=1, attempts=5)
            limited = HTTPError("https://example.invalid", 429, "mock", {"Retry-After": "7"}, None)
            mock = Mock(side_effect=[limited] + [completion('{"score":6}', {"cost":.001})] * 3 + [completion('{"score":4}')])
            run = Run(settings, bundle(), transport=mock)
            run.client.sleep = Mock()
            self.assertEqual(run.stage("score", lambda: run.client.complete("mock", "score", True)), '{"score":4}')
            self.assertEqual(mock.call_count, 5)
            self.assertEqual(run.client.sleep.call_count, 4)
            run.client.sleep.assert_any_call(7)
            self.assertEqual(run.db.execute("select count(*) from attempts where status='invalid_output'").fetchone()[0], 3)
            run.close()
