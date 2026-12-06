from pathlib import Path
import gzip,json,hashlib,sys
ROOT=Path(__file__).resolve().parents[1]
sys.path.insert(0,str(ROOT/'streamlit'))
import pandas as pd
from streamlit.testing.v1 import AppTest
from data1_research import calendar_subset, load_research, calendar_figure, results_figures, load_copy
from datetime import date
for p in (ROOT/'shiny/data1_research').rglob('*'):
 if p.is_file():assert p.read_bytes()==(ROOT/'streamlit/data1_research'/p.relative_to(ROOT/'shiny/data1_research')).read_bytes(),p.name
x=calendar_subset([], (date(2017,1,1),date(2018,12,31)));assert x.empty
x=calendar_subset(['us','gb'], (date(2017,1,1),date(2018,12,31)));assert len(x)==1460
x=calendar_subset(['vn'],(date(2017,1,1),date(2017,1,10)));assert len(x)==10 and not x.chart_observed.any()
f=calendar_figure(x,['vn'],str);assert all(pd.isna(v) for v in f.data[0].y) and len(f.layout.shapes)>=2
at=AppTest.from_file(str(ROOT/'streamlit/app.py'),default_timeout=120).run()
def check(name):
 assert not at.exception,[(e.message) for e in at.exception]
 print('PASS',name,flush=True)
def page(value):at.radio(key='d1r_page').set_value(value).run();check(value)
check('Full integrated app initialized with PCA, Data 1, Data 2, AI')
page('EDA')
at.button(key='d1r_clear').click().run();check('Clear country filter');assert len(at.info)>0
at.button(key='d1r_reset').click().run();check('Restore country filter');assert len(at.session_state['d1r_countries'])==4
at.radio(key='d1r_eda').set_value('시장 차이').run();check('Market comparison')
at.multiselect(key='d1r_market').set_value([]).run();check('Empty market comparison')
at.radio(key='d1r_eda').set_value('초기 인기').run();check('First-day popularity')
at.radio(key='d1r_initial').set_value(7).run();check('First-week popularity')
at.radio(key='d1r_eda').set_value('지속성과 확산').run();check('Longevity definitions and 90-day summaries')
assert not any(x.key=='d1_bridge_song' for x in at.selectbox)
geo_figs=[json.loads(e.proto.spec) for e in at.tabs[1].get('plotly_chart') if 'scattergeo' in e.proto.spec]
assert len(geo_figs)==2
assert not any(t.get('mode')=='lines' for f in geo_figs for t in f['data'] if t.get('type')=='scattergeo')
assert any(x.key=='d1_pair' for x in at.selectbox)
assert any('비슷하게 시작한 두 곡, 90일 뒤엔?' in x.value for x in at.markdown)
at.slider(key='d1_day').set_value(0).run();check('Pair map slider at first day in EDA')
at.slider(key='d1_day').set_value(89).run();check('Pair map slider restored in EDA')
assert '비슷한 두 곡·확장 탐색' not in at.radio(key='d1r_page').options

page('RQ1 · RQ2 · RQ3')
for label in at.radio(key='d1r_rq').options:
 at.radio(key='d1r_rq').set_value(label).run();check(label)
page('연구 결과')
assert any('+0.054' in x.value for x in at.markdown)
assert len(at.tabs[1].get('plotly_chart'))==3
_,_,w=load_copy();figs=results_figures(w)
assert list(figs['models'].data[0].x)==[x['est'] for x in w['models']]
assert list(figs['quiet'].data[0].x)==[w['models'][-1]['est'],w['quiet_fit'][0]['est']]
assert list(figs['auc'].data[-1].x)==[w['auc'][i]['auc'] for i in [2,4]]
assert all(abs((w['auc'][b]['auc']-w['auc'][a]['auc'])-g['diff'])<1e-14 for a,b,g in zip([1,3],[2,4],w['gain']))
page('추가 예측 비교')
assert not any(x.key in ('d1_pair','d1_bridge_song') for x in at.selectbox)
assert not any('scattergeo' in e.proto.spec for e in at.tabs[1].get('plotly_chart'))
assert len(at.tabs[1].get('plotly_chart'))==2
assert not any(x.key in ('d1_stay_sample','d1_step','d1_ax_x','d1_ax_y','d1_audio_single') for x in [*at.radio,*at.selectbox,*at.checkbox])
assert not any(any(t in x.value for t in ('② 오래 남은 곡','③ 첫날 순위','④ 퍼진 곡')) for x in at.markdown)
from data1_story import load_data1
saved=load_data1()
figures=[json.loads(e.proto.spec) for e in at.tabs[1].get('plotly_chart')]
for fig,expected in zip(figures,[list(saved['predict_big']['score']),list(saved['audio_cv']['roc_auc'])]):
 assert all(abs(x+0.5-y)<1e-12 for x,y in zip(fig['data'][0]['x'],expected))
 assert fig['layout']['xaxis']['range']==[0.5,1]
at.checkbox(key='d1_score_single').check().run();check('Prediction comparison single-market subset')
fig=json.loads(at.tabs[1].get('plotly_chart')[1].proto.spec)
assert all(abs(x+0.5-y)<1e-12 for x,y in zip(fig['data'][0]['x'],saved['audio_cv_single']['roc_auc']))
assert '전체 EDA 그림' not in at.radio(key='d1r_page').options
assert not any(x.key in ('d1r_catalog_section','d1r_catalog_plot') for x in at.selectbox)
catalog=pd.read_csv(ROOT/'streamlit/data1_research/figures.csv')
assert len(catalog)==90 and all((ROOT/'streamlit/data1_research/figures'/f'{i}.png').exists() for i in catalog.id)
page('연구 개요')
print('PASS Shared asset equality, calendar gap handling, all research sections and preserved explorer',flush=True)
