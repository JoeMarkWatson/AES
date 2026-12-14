import copy
import tempfile
import threading
import time
import unittest
from aes_inference import Run, InferenceError
from test_aes_inference import config, bundle

class ConcurrentTests(unittest.TestCase):
    def test_worker_bounds_and_resume(self):
        for workers in (1,2,4,8):
            with self.subTest(workers=workers), tempfile.TemporaryDirectory() as d:
                c=config(d);c.update(concurrency=workers,budget_usd=2,request_reserve_usd=.01)
                b=bundle();b['records']=[{**copy.deepcopy(b['records'][0]),'ID':f'fictional-{i}'} for i in range(8)]
                lock=threading.Lock();active=0;peak=0;calls=0
                def mock(*args):
                    nonlocal active,peak,calls
                    with lock: active+=1;peak=max(peak,active);calls+=1
                    time.sleep(.01)
                    with lock:active-=1
                    return {'usage':{'cost':.0001},'choices':[{'finish_reason':'stop','message':{'content':'{"score":3}'}}]}
                r=Run(c,b,transport=mock);r.execute();r.close()
                self.assertLessEqual(peak,workers);self.assertGreaterEqual(peak,min(workers,2));self.assertEqual(calls,416)
                r=Run(c,b,transport=mock);r.execute();r.close();self.assertEqual(calls,416)
    def test_response_cache_after_local_interruption(self):
        with tempfile.TemporaryDirectory() as d:
            c=config(d);c.update(budget_usd=1);calls=[]
            def mock(*args):
                calls.append(1);return {'usage':{'cost':.0001},'choices':[{'finish_reason':'stop','message':{'content':'{"score":3}'}}]}
            r=Run(c,bundle(),transport=mock);r.local.stage='unit'
            r.accounted(mock,{'test':1},'mock',1);r.close() # Response durable but stage not committed.
            r=Run(c,bundle(),transport=mock);r.local.stage='unit'
            r.accounted(mock,{'test':1},'mock',1);r.close();self.assertEqual(len(calls),1)
    def test_uncertain_interruption_blocks_duplicate(self):
        with tempfile.TemporaryDirectory() as d:
            c=config(d);c.update(budget_usd=1)
            def interrupted(*args):raise KeyboardInterrupt()
            r=Run(c,bundle(),transport=interrupted);r.local.stage='unit'
            with self.assertRaises(KeyboardInterrupt):r.accounted(interrupted,{},'mock',1)
            r.close()
            with self.assertRaises(InferenceError):Run(c,bundle(),transport=interrupted)
    def test_budget_and_process_lock(self):
        with tempfile.TemporaryDirectory() as d:
            c=config(d);c.update(budget_usd=.02,request_reserve_usd=.02,concurrency=4)
            def mock(*args):return {'usage':{'cost':.02},'choices':[{'finish_reason':'stop','message':{'content':'{"score":3}'}}]}
            r=Run(c,bundle(),transport=mock)
            with self.assertRaises(BlockingIOError):Run(c,bundle(),transport=mock)
            with self.assertRaises(InferenceError):r.execute()
            self.assertEqual(r.db.execute("select count(*) from attempts where status='complete'").fetchone()[0],1)
            r.close()
