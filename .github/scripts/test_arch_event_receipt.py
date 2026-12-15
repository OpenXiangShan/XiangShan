#!/usr/bin/env python3
"""Assert S/E-bounded architectural event attribution for both observer modes."""
import json
import os
from pathlib import Path
import subprocess
import tempfile

ROOT=Path(__file__).resolve().parent
SOURCE=ROOT/'arch_event_test.cpp'
DIFFTEST=Path(os.environ.get('DIFFTEST_DIR',''))
if not DIFFTEST.is_dir(): raise SystemExit('set DIFFTEST_DIR to the pinned DiffTest checkout')
compiler=os.environ.get('CXX','clang++')
exe=Path(tempfile.mkdtemp(prefix='roi-arch-event-test-'))/'test'
subprocess.run([compiler,'-std=c++17','-O2','-Wall','-Wextra','-Werror',
                '-I'+str(DIFFTEST/'src/test/csrc/common'),str(SOURCE),
                str(DIFFTEST/'src/test/csrc/common/looppoint.cpp'),'-o',str(exe)],check=True)
with tempfile.TemporaryDirectory(prefix='roi-arch-event-cases-') as td:
 root=Path(td);all_results=[]
 for mode in ('diff','nodiff'):
  d=root/mode;d.mkdir()
  (d/'layout.tsv').write_text('0x1000 4 0x13\n0x1004 4 0x13\n0x1008 4 0x13\n0x100c 4 0x13\n0x1010 4 0x13\n')
  (d/'region.cfg').write_text(f'''version 3\nregion 0\napp_begin 0x1000\napp_end 0x1100\nwarmup_regions 0\noutput {d/'receipt.json'}\ninstruction_layout {d/'layout.tsv'}\nstart_pc 0x1000\nstart_count 1\nstart_baseline 0\nstart_target 0\nstart_kind pc\nend_pc 0x1010\nend_count 1\nend_baseline 0\nend_target 0\nend_kind pc\n''')
  subprocess.run([str(exe),mode],env={**os.environ,'LP_REGION_CONFIG':str(d/'region.cfg')},check=True,capture_output=True,text=True)
  receipt=json.loads((d/'receipt.json').read_text());events=receipt['architectural_event_attribution'];sites=events['sites']
  assert events['exception_count']==3 and events['interrupt_count']==1,events
  assert len(sites)==3 and sum(e['count'] for e in sites)==4,sites
  assert all(100<e['first_cycle']<=e['last_cycle']<200 for e in sites),sites
  assert {(e['cause'],e['pc']) for e in sites}=={(13,'0x80001004'),(5,'0x80002000'),(8,'0x1004')},sites
  assert not any(e['cause']==1 for e in sites),sites
  assert next(e for e in sites if e['cause']==13)['mtval']=='0xdead0000'
  names={e['cause']:e['cause_name'] for e in sites}
  assert next(e for e in sites if e['cause']==13)['count']==2
  assert names[13]=='load_page_fault' and names[8]=='environment_call_from_u' and names[5]=='supervisor_timer_interrupt',names
  assert len(events['cause_counts'])==3
  all_results.append({'mode':mode,'status':'PASS','exception_count':3,'interrupt_count':1,'event_sites':3,'pre_S_and_S_excluded':True,'post_E_excluded':True,'fault_address_retained':True})
 print(json.dumps(all_results,indent=2))
