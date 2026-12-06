"""Verify protected code/data against the team's reviewed master, not a generated fixture."""
from pathlib import Path
import hashlib,json,subprocess
ROOT=Path(__file__).resolve().parents[1]
BASE='35f7ea7dfe6dd74d4b804bd21765e241ae070298'
def git(*args):return subprocess.check_output(['git',*args],cwd=ROOT)
# Audio's latest team edits must survive byte for byte.
for name in ['shiny/data1_story.R','shiny/data1_audio_module.R']:
 assert (ROOT/name).read_bytes()==git('show',f'{BASE}:{name}'),name
assert (ROOT/'streamlit/data1_story.py').read_bytes()==git('show','7c0e59a:streamlit/data1_story.py')
# Main app entry points allow only the Data1 import and the authorized presentation hook.
for name,before,after in [('shiny/app.R','source("data1_story.R",','source("data1_research.R",'),('streamlit/app.py','from data1_story import render_data1  # Data 1 화면 (R Shiny의 data1_story.R과 같은 6장면)','from data1_research import render_data1  # Data 1: 연구 개요·EDA·기존 RQ·연구 결과')]:
 old=git('show',f'{BASE}:{name}').decode()
 current=(ROOT/name).read_text()
 if name=='shiny/app.R':
  hook='# Shared Data1-style presentation; original controls and server remain unchanged.\nsource("prism_ui.R", local = TRUE, encoding = "UTF-8")\nui <- prism_style_ui(ui)\n\n'
  assert current.count(hook)==1
  current=current.replace(hook,'')
 assert current.splitlines()==old.replace(before,after).splitlines(),name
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
