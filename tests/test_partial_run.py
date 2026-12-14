import copy,json,tempfile,unittest
from aes_inference import Run
from test_aes_inference import config,bundle

class PartialRun(unittest.TestCase):
    def test_partial_then_full_reuses_checkpoints(self):
        with tempfile.TemporaryDirectory() as d:
            c=config(d);b=bundle();r2=copy.deepcopy(b['records'][0]);r2['ID']='fictional-2';b['records'].append(r2);calls=[]
            def mock(*args):
                calls.append(1);return {'choices':[{'finish_reason':'stop','message':{'content':'{"score":3}'}}]}
            r=Run(c,b,transport=mock);p=r.path;r.execute(record_ids=['fictional-1']);r.close()
            self.assertEqual(len(calls),52);self.assertFalse((p/'scores.csv').exists())
            self.assertEqual(json.loads((p/'status.json').read_text())['status'],'partial')
            r=Run(c,b,transport=mock);r.execute();r.close();self.assertEqual(len(calls),104)
            self.assertEqual(json.loads((p/'status.json').read_text())['status'],'complete')

    def test_authorization_cannot_expand_sample(self):
        from pathlib import Path
        from aes_inference import InferenceError
        with tempfile.TemporaryDirectory() as d:
            c=config(d);b=bundle();other=copy.deepcopy(b['records'][0]);other['ID']='fictional-2';b['records'].append(other)
            scope=Path(d)/'authorization.json';scope.write_text(json.dumps({'IDs':['fictional-1']}));c['authorization_file']=str(scope)
            calls=[]
            def mock(*args):
                calls.append(1);return {'choices':[{'finish_reason':'stop','message':{'content':'{"score":3}'}}]}
            r=Run(c,b,transport=mock)
            with self.assertRaises(InferenceError):r.execute()
            self.assertEqual(calls,[])
            r.execute(record_ids=['fictional-1']);r.close();self.assertEqual(len(calls),52)
