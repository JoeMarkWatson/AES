"""Write private full-run configs with approval disabled. No API calls."""
import json
from pathlib import Path
import sys
from aes_inference import ROOT, private_path


def prepare(destination):
    path=private_path(destination);path.mkdir(parents=True,exist_ok=True,mode=0o700)
    for name in ('deepseek','jev','qwen'):
        target=path/f'{name}.json'
        if target.exists():raise ValueError('Use a new config directory; existing configurations are protected')
    for name in ('deepseek','jev','qwen'):
        c=json.loads((ROOT/'config'/f'{name}.full.example.json').read_text())
        c.update(input_bundle=str(ROOT.parent/'mandarin_preparation/mandarin_bundle.json'),output_root=str(ROOT.parent/'openrouter_runs'))
        with (path/f'{name}.json').open('x') as f:json.dump(c,f,indent=2)
        (path/f'{name}.json').chmod(0o600)


if __name__=='__main__':
    prepare(sys.argv[1]);print('Private full-run configs prepared. Approval remains disabled; no requests made.')
