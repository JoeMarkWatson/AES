"""Authorized fictional-only pilot; sequential requests, persistent global USD 1 guard."""
import fcntl
import csv
import json
import os
from pathlib import Path
import stat
import sys
import time
import urllib.error
from aes_inference import Run, TASKS, InferenceError, ROOT, http_transport, private_path

# Authored fictional stems, not extracted survey wording. Existing pilot bundles are preserved.
STEMS = ['最近一周，我的生活', '家人还不知道的是', '一般来说，我觉得', '望向窗外时，我想',
         '我内心的真实想法', '和家人在一起时', '晚上休息时，我', '最近我打算', '我给自己的建议',
         '这几天身体的感觉', '厨房里的工具让我想到', '未来几天我的安排']
RESPONSES = [
 ['上周我考试失利，当时在教室里很失望。朋友陪我复习后，我渐渐恢复信心，周末又开心地去散步。',
  '学习也和朋友一起散步。','准备给他们一个生日惊喜。','轻松而有希望。','欣赏阳光和树木。','喜欢现在的生活。','让我感到温暖。','睡得安稳。','参加读书会。','给自己一些鼓励。','精神很好。','切水果，做一顿晚饭。','和朋友一起运动。'],
 ['上个月在家收到考试成绩时，我很难过。最近常为学习担心，有时提不起劲，但和朋友聊天后会好一点，我仍想逐步调整。',
  '常为学习担心，也有开心的时候。','最近有点疲惫。','时好时坏。','想想最近的压力。','需要休息，也希望慢慢好起来。','关心我，但有时不理解压力。','想事情，偶尔睡不踏实。','调整学习和休息时间。','找人聊聊压力。','有点累，运动后好一些。','切水果，但我今天懒得做饭。','试着恢复正常作息。'],
 ['几个月前考试失败后，我在家一直非常低落。如今几乎每天都感到空虚，无论做什么都没有乐趣，觉得自己毫无价值，未来也没有希望，连起床和吃饭都很费力。',
  '每天都很低落，什么都不想做。','长期觉得自己没有价值。','几乎一直绝望。','感到孤独，觉得未来没有希望。','已经很久没有感到快乐。','即使关心我，也无法让我摆脱空虚。','睡不着，反复责备自己。','什么也没有精力计划。','做很多事情，却连起床都困难。','总是疲惫，也没有食欲。','收在抽屉里，我没有精力做饭。','不知道能做什么，对一切都失去兴趣。']]


def execute(destination):
    dest = private_path(destination); dest.mkdir(mode=0o700, parents=True, exist_ok=True)
    lock = (dest/".pilot.lock").open("a")
    fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
    try:
        os.umask(0o077)
        keyfile = ROOT.parent / 'api_key/openrouter_pilot_key'
        if not os.environ.get('OPENROUTER_API_KEY'):
            if not keyfile.is_file() or stat.S_IMODE(keyfile.stat().st_mode) & 0o077:
                raise InferenceError('Private key file missing or permissions too broad')
            os.environ['OPENROUTER_API_KEY'] = keyfile.read_text().strip()
        bundle = {'fictional_pilot': True, 'tasks': {
            t: {'question': '虚构叙事练习：一次难过的经历' if t == 'E' else STEMS[int(t[2:])-1],
                'verified_original': True, 'source': 'fictional pilot tasks only'} for t in TASKS},
            'records': [{'ID': f'fictional-{level}', 'split': 'train', 'responses': dict(zip(TASKS, values))}
                        for level, values in zip(['low','moderate','high'], RESPONSES)]}
        if (dest/'fictional_bundle.json').exists():
            bundle=json.loads((dest/'fictional_bundle.json').read_text())
            if bundle.get('fictional_pilot') is not True or len(bundle['records']) != 3 or any(not r['ID'].startswith('fictional-') for r in bundle['records']):
                raise InferenceError('Existing bundle is not the three-person fictional pilot')
        else:
            (dest/'fictional_bundle.json').write_text(json.dumps(bundle,ensure_ascii=False,indent=2))
        budgetfile=dest/'budget.json'
        budget=json.loads(budgetfile.read_text()) if budgetfile.exists() else {'spent':0.0,'uncertain':False,'requests':[]}
        def persist():budgetfile.write_text(json.dumps(budget,indent=2))
        def guarded(payload,key,timeout):
            if budget['uncertain'] or budget['spent'] + .04 + .02 > 1:
                raise InferenceError('Pilot stopped: budget or uncertain billing')
            # Reserve before transmission; never assume a timed-out request was free.
            budget['uncertain']=True; persist();start=time.monotonic()
            try:
                response=http_transport(payload,os.environ['OPENROUTER_API_KEY'],timeout)
            except urllib.error.HTTPError as error:
                # Inspect only for a fixed diagnostic category; never retain raw error bodies.
                body=error.read().decode('utf-8',errors='replace').lower()
                category=('privacy_policy_filter' if 'data policy' in body or 'privacy' in body else
                          'endpoint_parameter_filter' if 'support' in body or 'parameter' in body else
                          'endpoint_not_found' if 'endpoint' in body else 'http_error')
                budget.setdefault('errors',[]).append({'http_status':error.code,'category':category})
                persist()
                raise
            cost=response.get('usage',{}).get('cost')
            if not isinstance(cost,(int,float)) or cost<0:
                raise InferenceError('Pilot stopped: no trustworthy reported cost')
            budget['spent']+=cost
            budget['requests'].append({'model':payload['model'],'provider':response.get('provider'),
                'seconds':time.monotonic()-start,'usage':response.get('usage',{}),'id':response.get('id')})
            budget['uncertain']=cost>.02 or budget['spent']>1;persist()
            if budget['uncertain']:raise InferenceError('Pilot stopped: unexpected cost')
            if len(budget['requests']) % 20 == 0:
                print('Completed requests:',len(budget['requests']),'reported USD:',round(budget['spent'],6),flush=True)
            return response
        conditions=[(m,'direct') for m in ('deepseek','jev','qwen')]+[(m,'translate_then_score') for m in ('deepseek','qwen')]
        for model,mode in conditions:
            c=json.loads((ROOT/'config'/f'{model}.example.json').read_text())
            c.update(output_root=str(dest/'runs'), input_bundle=str(dest/'fictional_bundle.json'), mode=mode, run_id='fictional_live_v1',
                     data_scope='fictional_only',approved_for_private_data=False,approved_for_fictional_data=True,
                     approval_reference='User authorized fictional-only pilot, maximum USD 1')
            # Short fictional texts; bounding output also bounds ordinary token charges.
            c['translation_max_tokens']=512
            b=bundle if mode=='direct' else {**bundle,'records':[bundle['records'][1]]}
            config_path=dest/f'{model}_{mode}.json'
            config_path.write_text(json.dumps(c,indent=2))
            run=Run(c,b,transport=guarded)
            try:
                run.execute();before=len(budget['requests']);run.execute()
                if len(budget['requests'])!=before:raise InferenceError('Resume unexpectedly repeated requests')
                print(model,mode,'complete; checkpoint replay made zero requests',flush=True)
            except InferenceError:
                print(model,mode,'failed; restrictions unchanged',flush=True)
                if budget['uncertain']:
                    raise
            finally:run.close()
        print('Total reported USD:',round(budget['spent'],6),flush=True)

    finally:
        lock.close()


if __name__=='__main__':
    try:execute(sys.argv[1])
    except Exception:
        print('Pilot stopped; inspect private status. No secrets or response text displayed.',file=sys.stderr)
        sys.exit(1)
