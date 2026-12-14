import json
import os
import tempfile
import unittest
from unittest.mock import patch
import run_fictional_pilot as pilot
import aes_inference as aes

class FictionalPilotTests(unittest.TestCase):
    def test_all_five_workflows_mock_only(self):
        calls=[]
        def mock(payload,key,timeout):
            calls.append(payload)
            usage={'prompt_tokens':100,'completion_tokens':8,'cost':.00001,
                   'completion_tokens_details':{'reasoning_tokens':0}}
            if 'questions' in payload:
                return {'answers':{'rating':{'type':'choice','choice':'3'}},'usage':usage,'provider':'mock'}
            return {'choices':[{'finish_reason':'stop','message':{'content':
                '{"score":3}' if 'response_format' in payload else 'Fictional English text.'}}],
                'usage':usage,'provider':'mock'}
        with tempfile.TemporaryDirectory() as d,patch.dict(os.environ,{'OPENROUTER_API_KEY':'fictional-mock-key'}),patch.object(pilot,'http_transport',side_effect=mock),patch('builtins.print'):
            pilot.execute(d)
            self.assertEqual(len(calls),624)
            self.assertLess(json.loads((pilot.Path(d)/'budget.json').read_text())['spent'],1)
            self.assertTrue(all(not any(label in json.dumps(p) for label in ('fictional-low','fictional-moderate','fictional-high')) for p in calls))
    def test_fictional_approval_does_not_authorize_human_bundle(self):
        with tempfile.TemporaryDirectory() as d:
            c=json.loads((aes.ROOT/'config/deepseek.example.json').read_text())
            c.update(data_scope='fictional_only',approved_for_fictional_data=True,output_root=d)
            with self.assertRaises(aes.InferenceError):aes.Run(c,{'tasks':{},'records':[]},transport=lambda *x:None)
