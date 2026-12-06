"""Research narrative composition. Existing audio implementation stays unchanged."""
import json
from pathlib import Path
from html import escape
import pandas as pd
import plotly.graph_objects as go
import streamlit as st

ROOT=Path(__file__).resolve().parent/'data1_research'
def load_journey():return json.loads((ROOT/'journey.json').read_text())
def flow(*items):
    content=''.join(f'<div style="flex:1;min-width:145px;padding:16px;background:#F0F7F2;border-left:3px solid #14633F;border-radius:4px">{escape(str(x))}</div>' for x in items)
    st.markdown(f'<div style="display:flex;flex-wrap:wrap;gap:12px;margin:22px 0;color:#26312B">{content}</div>',unsafe_allow_html=True)
def next_question(text):st.info('다음 질문 · '+text)
def eda_intro(i):
    j=load_journey()['eda'][i];st.markdown('#### '+j['question']);st.write(j['why'])
def eda_end(i):
    j=load_journey()['eda'][i];st.caption(j['finding']);next_question(j['next'])
def duration_demo():
    st.caption('설명용 가상 사례 · 한 시장에서 1·2·4·5일에 등장한 곡')
    items=''.join(f'<div style="padding:12px;border-radius:4px;background:{"#14633F" if d in [1,2,4,5] else "#EDF0ED"};color:{"white" if d in [1,2,4,5] else "#26312B"}">{d}일<br>{"등장" if d in [1,2,4,5] else "미등장"}</div>' for d in range(1,8))
    st.markdown(f'<div style="display:flex;flex-wrap:wrap;gap:8px">{items}</div>',unsafe_allow_html=True)
    st.write('누적 4일 · 최장 연속 2일 · 4일째 재진입. 전체 국가 중 한 곳이라도 등장한 날과 특정 시장 등장일은 서로 다릅니다.')
    flow('첫날 국가 집합 M1','90일 총 국가 집합 M90','첫날 이후 신규: M90 − M1','8–90일 신규: M90 − M7')
    st.caption('M7은 첫 7일에 진입한 국가의 집합입니다. 집합 차이로 세며 Global은 제외합니다.')
def journey_figures(finish):
    j=load_journey()['p1']
    dist=finish(go.Figure(go.Bar(x=['활동 ≤7일','90일 모두 활동','한 국가만','10개국 이상'],y=[j['short_pct'],j['full_pct'],j['single_pct'],j['ten_pct']],marker_color='#14633F')),'Project 1 · 분포 요약 (47,044곡)','곡 비율 (%)')
    relation=finish(go.Figure(go.Bar(x=['활동 1–7일','활동 90일'],y=[j['short_ten_pct'],j['full_ten_pct']],marker_color=['#A9CDB8','#14633F'])),'Project 1 · 10개국 이상 진입','각 활동 집단 내 비율 (%)')
    example=go.Figure()
    for name,y,color in [('가상 A · 첫날 동시',[5]*5,'#14633F'),('가상 B · 순차 진입',[1,2,3,4,5],'#E3A21A')]:
        example.add_trace(go.Scatter(x=[1,20,40,60,90],y=y,name=name,mode='lines+markers',line=dict(shape='hv',color=color)))
    finish(example,'설명용 가상 사례 · 같은 요약, 다른 과정','누적 진입 국가 수');example.update_xaxes(title='최초 진입 후 일수',range=[1,90]);example.update_yaxes(range=[0,6],dtick=1)
    return dist,relation,example

def render_journey(m,w,finish):
    j=load_journey();p1=j['p1'];st.subheader(j['main_question']);st.write(j['main_ko'])
    flow('Project 1 · Discovery','Project 2 · Exploration','Project 3 · Data Understanding','RQ → 관련성 → 예측','음향 특성 확장 → 연구 결과')
    st.markdown('### Research Background · 성공과 국가 간 확산')
    st.write('How is musical success made on Spotify? / How does music spread across borders?')
    st.write('두 질문을 연결하는 차트 지속성과 국가 간 확산의 관계에서 출발했습니다.')
    st.markdown('### Project 1 · What We Found');st.caption('2023–2024 · 최초 진입 후 90일 · Project 1 PDF 21–23쪽 · 원문 대조 완료')
    for c,label,value in zip(st.columns(4),['분석 곡','활동일 중앙값','국가 수 중앙값','Spearman ρ'],['47,044','8일','1개국','0.25']):c.metric(label,value)
    dist,relation,example=journey_figures(finish)
    a,b=st.columns(2);a.plotly_chart(dist,width='stretch',key='d1r_p1_distribution');b.plotly_chart(relation,width='stretch',key='d1r_p1_relation')
    st.write('대부분은 오래 남거나 여러 국가에 진입하지 못했지만, 활동 기간이 길수록 많은 국가에 진입하는 경향을 관측했습니다.')
    with st.expander('자료 출처와 확인 범위'):st.write(p1['source'])
    st.markdown('### Project 2 · What Was Missing')
    st.write('Project 2에서는 국가별 최초 진입과 다음 진입 경로를 탐색했습니다. 이제 초기 차트 반응이 이후 확산을 얼마나 설명하고 예측하는지 묻습니다.')
    with st.expander('Project 2 공개 화면 확인 범위'):st.write(j['project2_source_note'])
    st.dataframe(pd.DataFrame({'가상곡':['A','B'],'활동일':[90,90],'총 진입 국가':[5,5],'첫날 진입 국가':[5,1]}),hide_index=True)
    st.plotly_chart(example,width='stretch',key='d1r_example_steps')
    st.caption('설명용 가상 사례입니다. 같은 활동일·총 국가 수라도 최초 동시 진입과 순차 진입은 다릅니다.')
    st.write('같은 90일의 활동일과 국가 수만 비교하면 어느 현상이 먼저였는지 알기 어렵습니다.')
    with st.expander('요약에서 일별 기록으로 돌아간 이유'):
        st.write('시장별 관측 범위, 순위·재생 수의 변화, 누적·연속 활동일, 최초 동시 진입·이후 추가 진입과 국가별 진입 시점은 일별 기록에서 확인해야 합니다.')
    st.markdown('### Project 3 · Our New Approach');st.markdown('#### '+j['question']);st.write(j['question_ko'])
    flow('일별 기록 확인','초기 1–7일 / 이후 8–90일 분리','관련성 분석','추가 예측 정보 검증');st.caption(j['period_note'])
    st.markdown('### Data Structure & Cohort · 서로 다른 분석 집단')
    st.write('원자료 한 행 = 곡 × 시장 × 날짜. 같은 곡이 여러 날짜·시장에 등장하므로 기록 수와 곡 수가 다릅니다.')
    st.dataframe(pd.DataFrame({'가상곡':['A','A','A'],'시장':['미국','영국','미국'],'날짜':['Day 1','Day 1','Day 2']}),hide_index=True)
    st.caption('행의 의미를 설명하는 가상 예시이며 실제 관측값이 아닙니다.')
    flow(f"2017–2018 일별 기록 {m['records']:,}행",f"국가 차트 {m['tracks']:,}곡 · {m['markets']}시장")
    a,b=st.columns(2)
    a.info(f"전체 곡 EDA · 별도 정의\n\n동일 90일 관측 {m['eda_n']:,}곡")
    b.info(f"신곡 RQ · 별도 정의\n\n{w['n']:,}곡 → 공통 조정·예측 {w['n_same']:,}곡\n\n첫 주 확산 없는 조정 {w['n_quiet']:,}곡")
    st.caption('서로 다른 조건으로 정의한 분석 집단입니다. 모두 순차 필터링된 흐름이 아닙니다. Global은 국가 수에서 제외합니다.')

def research_design(w):
    j=load_journey();st.markdown('### Research Design · 초기 반응과 이후 성과의 분리')
    flow('Day 1–7 · 초기 정보','X · 최초 시장에서 등장한 일수 (1–7일)','Day 8–90 · 이후 성과','Y1 · 신규 국가 수 / Y2 · 신규 진입 여부')
    st.caption(j['cohort_definition']);st.write('첫 주 체류일은 전체 국가 활동일도, 최장 연속 활동일도 아닙니다. 최초 시장의 첫 7일 중 실제 등장한 날짜 수입니다.')
    st.caption(f"신곡 {w['n']:,}곡 · 공통 조정·예측 {w['n_same']:,}곡 · 첫 주 확산 없는 조정 {w['n_quiet']:,}곡")

def audio_finding():
    # Read existing results. No changes to audio implementation or its values.
    cv=pd.read_csv(Path(__file__).resolve().parent/'data1/audio_cv.csv')
    st.markdown('### Finding 4 · Beyond Chart Behavior')
    st.write(f"음향 매칭 {int(cv.n.iloc[0]):,}곡: 첫 주 반응 모형 AUC {cv.roc_auc.iloc[1]:.3f} → 대표 음향 추가 {cv.roc_auc.iloc[2]:.3f} → 전체 음향 PCA 추가 {cv.roc_auc.iloc[3]:.3f}")
    st.write('이 매칭 집단에서는 음향 정보를 더했을 때 ROC-AUC 개선이 관측되지 않았습니다. 개별 특성과의 관련성이 예측 성능 향상을 뜻하지는 않습니다.')
    st.caption('기존 음향 저장 결과의 요약입니다. 신곡 RQ와 별도 표본이며 점수를 직접 비교하지 않습니다.')
def findings_end():
    j=load_journey();audio_finding()
    with st.expander('연구 한계'):
        for text in j['limits']:st.write('• '+text)
    st.markdown('### From Data1 to Data2')
    flow('Data1 · What & Whether / 어떤 곡이 확산되는가?','Data2 · Where & How / 어디에 어떤 국가 간 패턴이 나타나는가?')
    st.write(j['transition'])
