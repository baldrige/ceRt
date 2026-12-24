#!/usr/bin/env python3
"""OT2025 publication statuses for the second test, by the frozen reader and the
site's own CourtListener lookup (gh-pages cases/below.json).
Usage: status_2025.py DIR (holding p/2025/petitions_2025.json, cases_below.json)"""
import collections
import json
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from classify import classify  # noqa: E402

d = Path(sys.argv[1])
P = json.loads((d / 'p/2025/petitions_2025.json').read_text(encoding='utf-8'))
C = json.loads((d / 'cases_below.json').read_text(encoding='utf-8'))
circuit = {k: v for k, v in C.items() if k.startswith('25-') and v['key'].startswith('ca') and v['key'].split('|')[0][2:].strip('0123456789') in ('', 'dc', 'f', 'fc')
           or k.startswith('25-') and v['key'].split('|')[0] in ('cadc', 'cafc')}
cl = {k: (v.get('about') or {}).get('s') for k, v in circuit.items()}
pet = {k: classify(v) for k, v in P.items()}
out = {k: {'pet': pet.get(k) or 'unclear', 'cl': cl.get(k) or 'unclear'} for k in sorted(set(pet) | set(circuit))}
both = [v for v in out.values() if 'unclear' not in v.values()]
print(len(out), 'petitions; petition', dict(collections.Counter(v['pet'] for v in out.values())),
      'CourtListener', dict(collections.Counter(v['cl'] for v in out.values())))
print(f'both read: {len(both)}, agreement {sum(v["pet"] == v["cl"] for v in both) / len(both):.3f}')
Path('data-raw/published_test/status_2025.json').write_text(json.dumps(out, separators=(',', ':')), encoding='utf-8', newline='\n')
