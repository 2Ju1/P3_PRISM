"""Verify protected code/data against the team's reviewed master, not a generated fixture."""
from pathlib import Path
import hashlib,json,subprocess
ROOT=Path(__file__).resolve().parents[1]
BASE='836cd4f'
def git(*args):return subprocess.check_output(['git',*args],cwd=ROOT)
# Only the approved RQ2 narrative, RQ entrance and related recap may change.
import re
def narrative_mask(name,text):
 if name=='shiny/data1_story.R':
  text,n=re.subn(r'    d1_block\("RQ 2 .*?(?=    d1_block\("RQ 3 )','<APPROVED_RQ2_COPY>\n',text,flags=re.S);assert n==1
 if name=='shiny/data1_journey.R':
  text,n=re.subn(r'd1r_design_ui<-function\(\).*?(?=D1R_RQ_NEXT<-list)','<APPROVED_RQ_ENTRANCE>\n',text,flags=re.S);assert n==1
  text,n=re.subn(r"   d1_block\('Overall:.*?(?=   d1r_next\(D1R_RQ_NEXT\[\[3\]\])",'<APPROVED_RECAP>\n',text,flags=re.S);assert n==1
 return text
for name in ['shiny/data1_story.R','shiny/data1_journey.R']:
 assert narrative_mask(name,(ROOT/name).read_text())==narrative_mask(name,git('show',f'{BASE}:{name}').decode()),name
name='shiny/data1_audio_module.R'
assert (ROOT/name).read_bytes()==git('show',f'{BASE}:{name}'),name
assert (ROOT/'streamlit/data1_story.py').read_bytes()==git('show','7c0e59a:streamlit/data1_story.py')
# Current task must not modify the main app, other teams, or Streamlit.
for name in ['shiny/prism_ui.R','shiny/www/prism-theme.css','streamlit/app.py','streamlit/data1_research.py','streamlit/data1_journey.py']:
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

# Authorised changes: Jiwon reflection and the new contribution section only.
import re
pattern=r'(          team_members == "Jiwon Hyung",).*?(          ifelse\(\n            team_members == "Seungyeon Yoo",)'
def without_jiwon(text):
 text=text.replace('    tableOutput("ai_reflection"),\n    h3("Contribution"),\n    tableOutput("ai_contribution")\n','    tableOutput("ai_reflection")\n')
 text=re.sub(r"  # Individual contributions summarised from the members' existing reflections\..*?(?=  # 팀원별 AI 사용 성찰)","",text,flags=re.S)
 result,n=re.subn(pattern,r'\1<JIWON_REFLECTION>\2',text,flags=re.S)
 assert n==1
 return result
assert without_jiwon((ROOT/'shiny/app.R').read_text())==without_jiwon(git('show',f'{BASE}:shiny/app.R').decode())
print("PASS Reflections and main app preserved outside authorised contribution/wording additions")
