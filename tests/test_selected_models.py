import json
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch
import aes_inference as aes
from test_aes_inference import bundle

class SelectedModels(unittest.TestCase):
    def test_three_conditions(self):
        for label in ('deepseek','jev','qwen'):
            with self.subTest(model=label), tempfile.TemporaryDirectory() as d:
                c=json.loads((aes.ROOT/'config'/f'{label}.example.json').read_text());c['output_root']=d
                calls=[]
                def mock(p,key,timeout):
                    calls.append(p)
                    if c['api']=='decisions':
                        self.assertNotIn('temperature',p);self.assertNotIn('max_tokens',p)
                        self.assertEqual(set(p['questions']['rating']['criteria']),set('12345'))
                        self.assertEqual(p['questions']['rating']['type'],'choice')
                        return {'answers':{'rating':{'type':'choice','choice':'4','probabilities':{'1':.9,'4':.1}}},'usage':{'input_tokens':100,'output_tokens':0,'cost':.00001}}
                    self.assertIn('do not perform a separate translation',p['messages'][0]['content'])
                    return {'choices':[{'finish_reason':'stop','message':{'content':'{"score":4}'}}]}
                r=aes.Run(c,bundle(),transport=mock);r.execute()
                self.assertEqual(len(calls),52)
                self.assertIn(',4,4,4,4', (r.path/'scores.csv').read_text());r.close()
    def test_decision_refusal_and_expected_score_rejected(self):
        c=json.loads((aes.ROOT/'config/jev.example.json').read_text())
        for answer in ({'type':'refusal'},{'type':'score','score':2.8},{'type':'choice','choice':'6'}):
            client=aes.OpenRouterClient(c,lambda _:None,transport=lambda *args:{'answers':{'rating':answer}})
            with self.assertRaises(aes.InferenceError):client.complete('fictional','score',True,{str(i):'fictional' for i in range(1,6)})
    def test_decisions_endpoint(self):
        with patch('urllib.request.urlopen',side_effect=RuntimeError('mock')) as opener:
            with self.assertRaises(RuntimeError):aes.http_transport({'questions':{}},'mock',1)
            self.assertEqual(opener.call_args.args[0].full_url,aes.DECISIONS_ENDPOINT)
    def test_no_translation_for_decisions(self):
        c=json.loads((aes.ROOT/'config/jev.example.json').read_text());c['mode']='translate_then_score'
        with self.assertRaises(aes.InferenceError):aes.validate_config(c)
