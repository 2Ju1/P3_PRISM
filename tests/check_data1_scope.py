"""Verify protected code/data against the team's reviewed master, not a generated fixture."""
from pathlib import Path
import hashlib,json,subprocess
ROOT=Path(__file__).resolve().parents[1]
BASE='c345d9c8600281ac1cf202f277bc93b8a1464ad7'
def git(*args):return subprocess.check_output(['git',*args],cwd=ROOT)
# Audio's latest team edits must survive byte for byte.
for name in ['shiny/data1_story.R','shiny/data1_audio_module.R']:
 assert (ROOT/name).read_bytes()==git('show',f'{BASE}:{name}'),name
assert (ROOT/'streamlit/data1_story.py').read_bytes()==git('show','7c0e59a:streamlit/data1_story.py')
# Current task must not modify the main app, other teams, or Streamlit.
for name in ['shiny/app.R','shiny/data1_journey.R','shiny/prism_ui.R','shiny/www/prism-theme.css','streamlit/app.py','streamlit/data1_research.py','streamlit/data1_journey.py']:
 assert (ROOT/name).read_bytes()==git('show',f'{BASE}:{name}'),name
# Every existing tracked asset other than narrative content in data1_research stays unchanged.
paths=['shiny/data1','shiny/data1_audio','shiny/data2','shiny/analysis_data','streamlit/data1','streamlit/analysis_data','shiny/data1_research','streamlit/data1_research','shiny/shoes','streamlit/shoes']
checked=0
for line in git('ls-tree','-r',BASE,'--',*paths).decode().splitlines():
 meta,name=line.split('\t');blob=meta.split()[2]
 data=(ROOT/name).read_bytes()
 assert hashlib.sha1(f'blob {len(data)}\0'.encode()+data).hexdigest()==blob,name
 checked+=1
assert checked>200
print(f'PASS Protected audio modules, Data2/main app code and {checked} existing analysis assets unchanged')
