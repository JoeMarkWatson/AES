"""Aggregate fictional-only pilot diagnostics; no request bodies or credentials printed."""
import csv
import json
from pathlib import Path
import sqlite3
import statistics
import sys


def summarize(root):
    root=Path(root)
    b=json.loads((root/'budget.json').read_text())
    out={'reported_usd':b['spent'],'billing_uncertain':b['uncertain'],'conditions':[]}
    for manifest in sorted((root/'runs').glob('**/manifest.json')):
        path=manifest.parent;c=json.loads(manifest.read_text())['config']
        db=sqlite3.connect(path/'stages.sqlite3')
        logs=[json.loads(x[0]) for x in db.execute('select metadata from requests')]
        status=dict(db.execute('select status,count(*) from stages group by status'));db.close()
        received=[x for x in logs if x['status']=='received' and not x.get('cache_reuse',False)]
        durations=[x['latency_seconds'] for x in received]
        tokens={}
        for x in received:
            u=x.get('usage',{})
            for k in ('prompt_tokens','completion_tokens','input_tokens','output_tokens'):
                tokens[k]=tokens.get(k,0)+(u.get(k) or 0)
            details=u.get('completion_tokens_details') or u.get('output_tokens_details') or {}
            if 'reasoning_tokens' in details:tokens['reported_reasoning_tokens']=tokens.get('reported_reasoning_tokens',0)+(details['reasoning_tokens'] or 0)
        result={'model':c['model'],'mode':c['mode'],'routing':c['provider'],
            'providers':sorted(set(str(x.get('provider')) for x in received)),
            'requests':len(received),'cost':sum(x.get('usage',{}).get('cost') or 0 for x in received),
            'stage_status':status,'errors':sum(x['status']!='received' for x in logs),
            'tokens':tokens,'latency_mean':statistics.mean(durations) if durations else None,
            'latency_p95':sorted(durations)[min(len(durations)-1,int(.95*len(durations)))] if durations else None}
        if (path/'scores.csv').exists():
            rows=list(csv.DictReader((path/'scores.csv').open()))
            cols=[k for k in rows[0] if k not in ('ID','split')]
            result['valid_scores']=sum(r[k] in ('1','2','3','4','5') for r in rows for k in cols)
            result['missing_scores']=sum(r[k]=='' for r in rows for k in cols)
            result['mean_scores']={r['ID'].replace('fictional-',''):round(statistics.mean(int(r[k]) for k in cols if r[k]),4) for r in rows}
            if len(rows)==3:
                result['ordered_low_moderate_high']=sum(int(rows[0][k])<=int(rows[1][k])<=int(rows[2][k]) for k in cols)
                result['full_692_projection_usd']=result['cost']*692/3
                result['full_692_serial_hours']=sum(durations)*692/3/3600
        out['conditions'].append(result)
    return out


if __name__=='__main__':
    print(json.dumps(summarize(sys.argv[1]),indent=2))
