"""Standalone start/resume launcher. All progress and artifacts stay private."""
import csv
import copy
import hashlib
import json
import os
from pathlib import Path
import sqlite3
import ssl
import sys
import time
import urllib.request
import certifi
from aes_inference import ROOT, TASKS, Run, digest, load_bundle, private_path, InferenceError


def load_qwen_translations(source, original):
    source = private_path(source)
    manifest = json.loads((source / "manifest.json").read_text())
    status = json.loads((source / "status.json").read_text())
    identity = {key: manifest[key] for key in ("config", "bundle_hash", "rubrics", "software_hash", "version")}
    config = identity["config"]
    if (config["model"] != "qwen/qwen3.8-27b" or config["mode"] != "translate_then_score"
            or manifest["bundle_hash"] != digest(original)
            or manifest["fingerprint"] != digest(identity)
            or status["run_fingerprint"] != manifest["fingerprint"]
            or status["status"] != "complete" or status["respondents"] != len(original["records"])):
        raise InferenceError("Qwen translations are not from the expected completed condition")
    translated = copy.deepcopy(original)
    db = sqlite3.connect((source / "stages.sqlite3").as_uri() + "?mode=ro", uri=True)
    try:
        translations = dict(db.execute(
            "SELECT key, value FROM stages WHERE status IN ('complete','missing') AND (key LIKE 'question:%' OR key LIKE 'response:%')"
        ))
    finally:
        db.close()

    def get(key):
        value = json.loads(translations[key])
        if value is None:  # Explicitly missing in the completed Qwen checkpoints.
            return None
        if not isinstance(value, str) or not value.strip():
            raise InferenceError("Missing or invalid Qwen translation")
        return value

    for task in TASKS:
        translated["tasks"][task]["question"] = get(f"question:{task}")
    for record in translated["records"]:
        for task, value in record["responses"].items():
            if isinstance(value, str) and value.strip():
                record["responses"][task] = get(f"response:{record['ID']}:{task}")
    return translated


def execute(config_path, deepseek_resume=False, skip_exhausted=False):
    os.umask(0o077)
    c=json.loads(Path(config_path).read_text())
    permitted={'deepseek/deepseek-v4.1-flash-1017':('deepinfra/fp8','DeepInfra',5),
               'typesafe/jev-1.14':('typesafe/zdr','TypeSafe',5),
               'qwen/qwen3.8-27b':('deepinfra/fp8','DeepInfra',10)}
    endpoint,serving,cap=permitted[c['model']]
    assert c['provider']['only']==[endpoint] and c['provider']['zdr'] is True
    assert c['provider']['data_collection']=='deny' and c['provider']['allow_fallbacks'] is False
    allowed_modes = ('direct', 'score_translated') if c['api'] == 'decisions' else ('direct', 'translate_then_score')
    assert c['mode'] in allowed_modes and c['concurrency']==4 and c['budget_usd']==cap
    synthetic=c.get('data_scope')=='synthetic'
    if synthetic and (c.get('approved_for_private_data') is not True or not c.get('approval_reference')):
        raise InferenceError('Explicit approval is required before starting synthetic scoring')
    if synthetic and hashlib.sha256(private_path(c['input_bundle']).read_bytes()).hexdigest() != c.get('input_bundle_sha256'):
        raise InferenceError('Synthetic input bundle differs from offline preparation')
    if deepseek_resume and c['model'] != 'deepseek/deepseek-v4.1-flash-1017':
        raise InferenceError('This resume setting applies only to DeepSeek')
    if skip_exhausted and c['mode'] != 'translate_then_score':
        raise InferenceError('This recovery setting applies only to translate-then-score runs')
    ctx=ssl.create_default_context(cafile=os.environ.get('SSL_CERT_FILE') or certifi.where())
    with urllib.request.urlopen('https://openrouter.ai/api/v1/endpoints/zdr',context=ctx,timeout=30) as f:registry=json.load(f)
    eligible=[e for e in registry['data'] if e['model_id']==c['model'] and e['tag']==endpoint and e.get('safety_retention') is False]
    assert len(eligible)==1
    b=load_bundle(c['input_bundle'])
    assert len(b['records'])==(3000 if synthetic else 692) and not b.get('fictional_pilot')
    assert synthetic==(b.get('data_scope')=='synthetic')
    if c['mode'] == 'score_translated':
        b = load_qwen_translations(c['translation_source'], b)
    if not os.environ.get('OPENROUTER_API_KEY'):
        raise InferenceError('Set OPENROUTER_API_KEY in the environment.')
    r=Run(c,b,allow_api=True,compatible_software_hash=(
        '382fd9e86bf4350e25da135306b663fc1648856dd3214c723608ce800793bf9c'
        if c['mode'] == 'translate_then_score' else None))
    try:
        if synthetic:
            r.db.execute("CREATE INDEX IF NOT EXISTS attempt_lookup ON attempts(stage,payload,status)")
            r.db.commit()
        if deepseek_resume:
            # Apply operational settings after verifying the original checkpoint identity.
            r.c.update(concurrency=10, request_reserve_usd=.05)
        stamp=time.strftime('%Y%m%d_%H%M%S')
        if skip_exhausted:
            r.c.update(attempts=10, skip_exhausted_outputs=True)
            (r.path/f'recovery_policy_{stamp}.json').write_text(json.dumps(
                {'attempts':10,'exhausted_outputs':'missing','count_prior_invalid_attempts':True}))
        (r.path/f'zdr_check_{stamp}.json').write_text(json.dumps({'checked_at':stamp,'endpoint':eligible[0],'routing':c['provider']},indent=2))
        started=time.monotonic();prior=r.db.execute("select count(*) from stages where status='complete'").fetchone()[0]
        print(time.strftime('%F %T'),'Starting/resuming; completed checkpoints:',prior,'budget USD:',cap,
              'workers:',r.c['concurrency'],'reservation USD:',r.c['request_reserve_usd'],flush=True)
        original=r.client.ledger;received=[0]
        def ledger(m):
            original(m)
            if m['status']=='received' and not m.get('cache_reuse'):
                expected_model = 'typesafe/jev-1.14-20261014' if c['api']=='decisions' else c['model']
                wrong_route = m.get('provider')!=serving or (synthetic and m.get('model')!=expected_model)
                if wrong_route and not (m.get('provider') is None and m.get('upstream_timeout')):
                    r.stop.set();raise InferenceError('Unexpected serving provider or model; stopped')
                received[0]+=1
                if received[0]%250==0:
                    with r.mutex:
                        done=r.db.execute("select count(*) from stages where status='complete'").fetchone()[0]
                        spent=r.db.execute("select coalesce(sum(cost),0) from attempts").fetchone()[0]
                    print(time.strftime('%F %T'),'complete scores:',done,'reported USD:',round(spent,6),flush=True)
        r.client.ledger=ledger
        r.execute()
        with (r.path/'scores.csv').open() as f:rows=list(csv.DictReader(f))
        columns=[t+s for t in ['E']+[f'SC{i}' for i in range(1,13)] for s in 'abcd']
        respondents=len(b['records'])
        assert len(rows)==respondents and len({x['ID'] for x in rows})==respondents
        assert set(rows[0])=={'ID','split',*columns}
        assert {x['ID']:x['split'] for x in rows}=={x['ID']:x['split'] for x in b['records']}
        values=[x[k] for x in rows for k in columns]
        assert all(v in ('','1','2','3','4','5') for v in values)
        logs=[json.loads(x[0]) for x in r.db.execute('select metadata from requests')]
        rec=[x for x in logs if x['status']=='received' and not x.get('cache_reuse')]
        lat=sorted(x['latency_seconds'] for x in rec)
        summary={'model':c['model'],'status':'complete','respondents':respondents,
          'train':sum(x['split']=='train' for x in rows),'test':sum(x['split']=='test' for x in rows),
          'valid_scores':sum(v!='' for v in values),'missing_scores':values.count(''),
          'exhausted_stages':dict(r.db.execute("SELECT substr(key,1,instr(key,':')-1), count(*) FROM stages WHERE status='missing' GROUP BY 1")),
          'distribution':{str(i):values.count(str(i)) for i in range(1,6)},
          'reported_usd':r.db.execute("select coalesce(sum(cost),0) from attempts").fetchone()[0],
          'uncertain_reserved_usd':r.db.execute("select coalesce(sum(reserve),0) from attempts where cost IS NULL").fetchone()[0],
          'serving_providers':sorted(set(str(x.get('provider')) for x in rec)),
          'mean_latency':sum(lat)/len(lat),'p95_latency':lat[int(.95*len(lat))],
          'session_seconds':time.monotonic()-started,'reused_initial_checkpoints':prior,
          'transport_errors':sum(x['status']=='transport_error' for x in logs),
          'validation_errors':sum(x['status']=='validation_or_request_error' for x in logs),
          'tokens':{k:sum(x.get('usage',{}).get(k) or 0 for x in rec) for k in ('prompt_tokens','completion_tokens','input_tokens','output_tokens')}}
        (r.path/'completion_summary.json').write_text(json.dumps(summary,indent=2))
        print(time.strftime('%F %T'),'COMPLETE:',summary['valid_scores'],'valid scores; reported USD:',round(summary['reported_usd'],6),'uncertain reserve:',summary['uncertain_reserved_usd'],flush=True)
    finally:r.close()


if __name__=='__main__':
    try:
        if sys.argv[2:] not in ([], ['--deepseek-resume'], ['--skip-exhausted']):
            raise ValueError('Unknown launcher arguments')
        execute(sys.argv[1], deepseek_resume='--deepseek-resume' in sys.argv[2:],
                skip_exhausted='--skip-exhausted' in sys.argv[2:])
    except BaseException as error:
        print(time.strftime('%F %T'),'STOPPED:',type(error).__name__,'Inspect private checkpoints before resuming; no response or credential details logged.',flush=True)
        sys.exit(1)
