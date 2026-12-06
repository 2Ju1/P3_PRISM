"""Research context around the team's existing first-week RQs. No model fitting."""
import json
from html import escape
from pathlib import Path
from datetime import date
import numpy as np
import pandas as pd
import plotly.graph_objects as go
from plotly.subplots import make_subplots
import streamlit as st
from data1_story import render_data1 as render_existing_explorer, render_pair_comparison

ROOT = Path(__file__).resolve().parent / 'data1_research'
GREEN, GOLD, LIGHT = '#14633F', '#E3A21A', '#A9CDB8'
PAGES = ['연구 개요','EDA','RQ1 · RQ2 · RQ3','연구 결과','확장 탐색','전체 EDA 그림']

@st.cache_data
def load_research():
    return {name: pd.read_csv(ROOT/f'{name}.csv.gz') for name in
            ['calendar','markets','rank_streams','early_bins','definitions','horizons','quality','normalization','longevity','initial_markets']}

@st.cache_data(max_entries=2)
def _load_copy(fingerprints):
    return tuple(json.loads((ROOT/name).read_text()) for name,_ in fingerprints)


def load_copy():
    # Asset edits must invalidate cached copy in an already running app.
    names=['content.json','metadata.json','firstweek.json']
    return _load_copy(tuple((name,(ROOT/name).stat().st_mtime_ns) for name in names))

def finish(fig, title='', y=''):
    fig.update_layout(title=title, height=420, paper_bgcolor='white', plot_bgcolor='white',
                      font=dict(color='#26312B'), margin=dict(t=55,b=75,l=55,r=25),
                      legend=dict(orientation='h',y=-.2), yaxis_title=y)
    fig.update_xaxes(showgrid=False)
    fig.update_yaxes(gridcolor='#E5EAE7')
    return fig

def calendar_subset(countries, dates):
    x=load_research()['calendar']
    if not countries or len(dates)!=2 or dates[0]>dates[1]: return x.iloc[:0].copy()
    return x.loc[x.country.isin(countries) & x.date.between(str(dates[0]),str(dates[1]))].copy()

def calendar_figure(x, countries, ko):
    fig=make_subplots(rows=len(countries),cols=1,shared_xaxes=True,subplot_titles=[ko(c) for c in countries],vertical_spacing=.08)
    for i,c in enumerate(countries,1):
        z=x.loc[x.country.eq(c)].sort_values('date')
        obs=z.chart_observed.eq(True)
        values=z['rows'].where(obs,np.nan)
        fig.add_trace(go.Scatter(x=z.date.tolist(),y=values.tolist(),mode='lines',name=ko(c),connectgaps=False,
                                line=dict(color='#3569A8',width=2),showlegend=False),row=i,col=1)
        missing=~obs
        runs=(missing.ne(missing.shift()) | pd.to_datetime(z.date).diff().dt.days.ne(1)).cumsum()
        for _,g in z.loc[missing].groupby(runs[missing]):
            fig.add_vrect(x0=g.date.iloc[0],x1=(pd.Timestamp(g.date.iloc[-1])+pd.Timedelta(days=1)).isoformat(),
                          fillcolor='#D5D9DE',opacity=.65,line_width=0,row=i,col=1)
        fig.add_hline(y=200,line_dash='dot',line_color='#9AA4AA',row=i,col=1)
        fig.update_yaxes(range=[0,210],row=i,col=1)
    finish(fig,'파란선: 실제 차트 기록 수 · 회색: 미관측 · 점선: 200개','기록 수')
    fig.update_layout(height=max(400,180*len(countries)))
    return fig

def columns(labels, values, title, y):
    return finish(go.Figure(go.Bar(x=list(labels),y=list(values),marker_color=GREEN)),title,y)

def ranges(labels, x, lo, hi, title, axis):
    fig=go.Figure(go.Scatter(x=list(x),y=list(labels),mode='markers',marker=dict(color=GREEN,size=12),
      error_x=dict(type='data',symmetric=False,array=(np.array(hi)-x).tolist(),arrayminus=(np.array(x)-lo).tolist())))
    fig.add_vline(x=0,line_dash='dot',line_color='#888')
    finish(fig,title);fig.update_xaxes(title=axis);fig.update_yaxes(autorange='reversed');return fig

def render_overview(c,m):
    st.subheader(c['title']);st.write(c['purpose'])
    for col,item in zip(st.columns(3),c['route']):
        with col.container(border=True):st.markdown('**'+item['title']+'**');st.write(item['text'])
    for col,label,key in zip(st.columns(4),['원자료 기록','국가 차트 곡','90일 EDA 대상','신곡 RQ 대상'],['records','tracks','eda_n','firstweek_n']):
        col.metric(label,f'{m[key]:,}')
    st.caption(c['cohort_note'])
    with st.expander('연구 배경과 비교 단위'):
        st.write('기존 요약 자료의 지속성·국가 수 비교를 출발점으로, 일별 자료에서 관측 조건과 초기 상태를 확인했습니다. 여기서는 현재 팀 앱의 첫 주 분석 RQ1~3을 유지합니다.')
        st.write('한 행은 곡·시장·날짜의 차트 기록입니다. 같은 곡이 여러 시장에 있으면 행 수와 고유 곡 수가 달라집니다. Global은 국가 수에서 제외합니다.')

def render_eda(c,ko,lang):
    d=load_research(); section=st.radio('탐색 주제',['데이터 관측','시장 차이','초기 인기','지속성과 확산'],horizontal=True,key='d1r_eda')
    if section=='데이터 관측':
        st.subheader('시장별로 정말 같은 차트를 관측했을까?');st.write(c['quality_why'])
        choices=sorted(d['calendar'].country.unique())
        if 'd1r_countries' not in st.session_state:st.session_state.d1r_countries=['us','gb','jp','vn']
        a,b=st.columns([2,1])
        a.multiselect('표시할 시장 · 최대 8개',choices,format_func=ko,key='d1r_countries',max_selections=8)
        dates=b.date_input('관측 기간',(date(2017,1,1),date(2018,12,31)),min_value=date(2017,1,1),max_value=date(2018,12,31),key='d1r_dates')
        a,b=st.columns(2)
        a.button('전체 해제',on_click=lambda:st.session_state.update(d1r_countries=[]),key='d1r_clear')
        b.button('기본 4개 복원',on_click=lambda:st.session_state.update(d1r_countries=['us','gb','jp','vn']),key='d1r_reset')
        cc=st.session_state.d1r_countries;x=calendar_subset(cc,dates)
        if x.empty:st.info('비교할 국가와 올바른 날짜 범위를 선택해 주세요.');return
        obs=x.chart_observed.eq(True)
        st.caption(f'표시 시장 {len(cc)} · 시장×날짜 {len(x):,} · 관측 시장일 {int(obs.sum()):,} · 국가·날짜는 이 차트에만 적용')
        st.plotly_chart(calendar_figure(x,cc,ko),width='stretch')
        st.caption('미관측 날짜를 0으로 채우거나 선으로 연결하지 않습니다. 자료가 없는 기간은 곡의 미등장이 아닙니다.')
    elif section=='시장 차이':
        st.subheader('같은 재생 수가 같은 인기일까?');st.write(c['market_why'])
        cc=st.multiselect('비교 시장',sorted(d['markets'].country),default=['us','gb','br','jp'],format_func=ko,max_selections=8,key='d1r_market')
        if not cc:st.info('비교 시장을 하나 이상 선택해 주세요.');return
        metric=st.radio('인기 지표',['재생 수','해당 차트 재생 점유율'],horizontal=True,key='d1r_metric')
        fig=go.Figure();col='mean_streams' if metric=='재생 수' else 'mean_share'
        for country in cc:
            z=d['rank_streams'].loc[d['rank_streams'].country.eq(country)].sort_values('rank')
            fig.add_trace(go.Scatter(x=z['rank'].tolist(),y=z[col].tolist(),mode='lines',name=ko(country)))
        st.plotly_chart(finish(fig,'순위별 평균 '+metric,metric),width='stretch')
        st.caption('2017–2018 시장×원래 순위별 평균. 시장 선택은 이 비교만 변경합니다. 기간 필터는 제공하지 않습니다.')
        z=d['markets'].loc[d['markets'].country.isin(cc)].copy();z['시장']=z.country.map(ko)
        st.dataframe(z[['시장','unique_tracks','observed_days','min_daily_rows','max_daily_rows']],hide_index=True)
    elif section=='초기 인기':
        st.subheader('처음의 인기와 이후 성과는 어떻게 이어질까?');st.write(c['popularity_why'])
        days=st.radio('초기 관측 기간',[1,7],horizontal=True,key='d1r_initial')
        z=d['early_bins'].loc[d['early_bins'].observation_days.eq(days)].sort_values('popularity_bin')
        a,b=st.columns(2)
        for col,y,title in [(a,'mean_future_days','이후 고유 등장일'),(b,'mean_future_markets','이후 추가 시장 수')]:
            fig=go.Figure(go.Scatter(x=z.popularity_bin.tolist(),y=z[y].tolist(),mode='lines+markers',line=dict(color=GREEN),customdata=z.n.tolist(),hovertemplate='상대 순위 %{x}<br>평균 %{y:.2f}<br>곡 수 %{customdata}<extra></extra>'))
            fig.update_xaxes(title='상대 순위 구간 · 0에 가까울수록 상위')
            col.plotly_chart(finish(fig,title,title),width='stretch')
        st.caption(f'동일 90일 EDA 표본 {int(z.n.sum()):,}곡 · 곡별 초기 상대 순위 구간의 평균. 첫날은 2–90일, 첫 7일은 8–90일의 성과로 미래 구간이 달라 점수를 직접 비교하지 않습니다.')
        st.write('이 그림은 전체 곡의 기술통계입니다. 신곡의 첫 주 체류일에 관한 RQ1~3의 조정 결과는 별도로 확인합니다.')
    else:
        st.subheader('오래 남은 날과 새 나라 진입을 어떻게 셀까?');st.write(c['longevity_why'])
        a,b=st.columns(2)
        a.info('누적 등장일: 1·2·4·5일에 있으면 4일\n\n최장 연속 등장일: 같은 예에서 2일 (설명용 가상 사례)')
        b.info('첫날 2개국 → 90일 내 총 5개국이면 이후 추가 진입은 3개국입니다. (설명용 가상 사례)')
        z=d['longevity'];fig=go.Figure()
        fig.add_bar(x=z['group'].tolist(),y=z.mean_total_markets.tolist(),name='90일 총 진입 시장',marker_color=LIGHT)
        fig.add_bar(x=z['group'].tolist(),y=z.mean_new8_90.tolist(),name='8–90일 추가 시장',marker_color=GREEN)
        st.plotly_chart(finish(fig,'같은 90일에서 활동일별 서로 다른 성과','평균 시장 수'),width='stretch')
        st.caption(f'90일 고유 등장일별 {int(z.n.sum()):,}곡 · 총 시장은 최초 진입부터 90일까지, 추가 시장은 첫 7일 뒤 처음 진입한 시장. 서로 기간과 정의가 다릅니다. 인과효과가 아닙니다.')
        with st.expander('원자료 전체의 지속 기간 정의별 분포'):
            st.dataframe(d['definitions'],hide_index=True)
            st.caption('이 표는 전체 관측 기간의 고유 곡·곡×시장 단위별 정의를 비교합니다. 같은 90일 집단의 표가 아닙니다.')
        render_pair_comparison(lang,ko)
        st.info(c['pair_transition'])

def render_firstweek(c,w):
    st.subheader('첫 주와 그 이후를 나눈 세 연구 질문')
    st.caption(c['cohort_note'])
    choice=st.radio('연구 질문',c['rq_labels'],key='d1r_rq')
    if choice==c['rq_labels'][0]:
        g=pd.DataFrame(w['groups']);st.plotly_chart(columns(g.group,g['mean'],'8–90일 새 국가 수','평균 국가 수'),width='stretch')
        z=pd.DataFrame(w['models']);labels=['보정 전','첫날 조건 고려','아티스트 이력 추가','레이블 추가']
        st.plotly_chart(ranges(labels,z.est.to_numpy(),z.lo.to_numpy(),z.hi.to_numpy(),'하루 더 머물 때의 차이','추가 국가 수 차이'),width='stretch')
        st.caption(f"그룹 비교 {w['n']:,}곡 · 모형의 동일 조정 표본 {w['n_same']:,}곡. 점은 관계 추정치, 선은 95% 구간.")
    elif choice==c['rq_labels'][1]:
        e=pd.DataFrame(w['early']);st.plotly_chart(columns(['2–7일 확산 없음','이미 확산'],100*e.any_new,'8–90일에 새 국가에 간 비율','곡 비율 (%)'),width='stretch')
        z=pd.DataFrame([w['models'][-1],w['quiet_fit'][0]])
        st.plotly_chart(ranges(['전체 조정 집단','2–7일 확산 없는 집단'],z.est.to_numpy(),z.lo.to_numpy(),z.hi.to_numpy(),'하루 더 머물 때의 관계','추가 국가 수 차이'),width='stretch')
        st.caption(f"전체 {w['n_same']:,}곡 / 첫 주 확산 없는 {w['n_quiet']:,}곡. 서로 다른 집단의 조건부 관련성입니다.")
    else:
        z=pd.DataFrame(w['auc']);fig=ranges(z.model,z.auc.to_numpy(),z.lo.to_numpy(),z.hi.to_numpy(),'첫 주 정보와 ROC-AUC','ROC-AUC')
        fig.update_xaxes(range=[.5,1]);st.plotly_chart(fig,width='stretch')
        z=pd.DataFrame(w['gain']);st.plotly_chart(ranges(z['compare'],z['diff'].to_numpy(),z.lo.to_numpy(),z.hi.to_numpy(),'첫 주 체류일의 추가 정보','ROC-AUC 차이'),width='stretch')
        st.caption(f"신곡 {w['n_auc']:,}곡 · 아티스트 분리 5겹 교차검증 · 구간은 아티스트 부트스트랩 1,000회. ROC-AUC는 정답률이 아닌 순위 구분 능력입니다. 시간순 검증 결과와 직접 비교하지 않습니다.")
    st.success(c['findings'][c['rq_labels'].index(choice)]['text'])

def results_figures(w):
    """Same saved estimates in both apps; no fit and no synthetic interval."""
    z=pd.DataFrame(w['models'])
    models=ranges(['보정 전','첫날 조건 고려','아티스트 이력 추가','레이블 추가'],
                  z.est.to_numpy(),z.lo.to_numpy(),z.hi.to_numpy(),'','하루당 추가 국가 수')
    q=pd.DataFrame([w['models'][-1],w['quiet_fit'][0]])
    quiet=ranges([f"전체<br>{w['n_same']:,}곡",f"첫 주 확산 없음<br>{w['n_quiet']:,}곡"],
                 q.est.to_numpy(),q.lo.to_numpy(),q.hi.to_numpy(),'','하루당 추가 국가 수')
    for fig,data in [(models,z),(quiet,q)]:
        fig.update_traces(mode='markers+text',text=[f'{v:+.3f}' for v in data.est],textposition='top center',showlegend=False)
        fig.update_xaxes(range=[min(0,float(data.lo.min()))-.008,float(data.hi.max())+.008])
        fig.update_layout(height=350,margin=dict(t=30,b=65,l=10,r=25))
        fig.update_yaxes(automargin=True)
    labels=['첫날 조건','첫날 조건 + 2–7일 확산']
    before=[w['auc'][i]['auc'] for i in [1,3]]
    after=[w['auc'][i]['auc'] for i in [2,4]]
    auc=go.Figure()
    for label,a,b in zip(labels,before,after):
        auc.add_trace(go.Scatter(x=[a,b],y=[label,label],mode='lines',line=dict(color=LIGHT,width=5),showlegend=False,hoverinfo='skip'))
    hover=[f"{label}<br>증가 {g['diff']:+.4f}<br>증가분 95% 구간 {g['lo']:+.4f} ~ {g['hi']:+.4f}" for label,g in zip(labels,w['gain'])]
    auc.add_trace(go.Scatter(x=before,y=labels,mode='markers+text',name='체류일 추가 전',marker=dict(color='#697A70',symbol='circle',size=12),
                            text=[f'{v:.3f}' for v in before],textposition='bottom center',hovertext=hover,hoverinfo='text+x'))
    auc.add_trace(go.Scatter(x=after,y=labels,mode='markers+text',name='체류일 추가',marker=dict(color=GREEN,symbol='diamond',size=13),
                            text=[f'{v:.3f}' for v in after],textposition='top center',hovertext=hover,hoverinfo='text+x'))
    finish(auc,'');auc.update_layout(height=310,margin=dict(t=25,b=85,l=10,r=35))
    auc.update_xaxes(title='ROC-AUC · 높을수록 순위 구분 능력이 좋음',range=[min(before)-.02,max(after)+.025])
    auc.update_yaxes(autorange='reversed',automargin=True)
    return {'models':models,'quiet':quiet,'auc':auc}


def render_results(c,w):
    st.subheader('데이터를 살펴본 뒤 무엇을 확인했을까?')
    for col,item in zip(st.columns(3),c['findings']):
        with col.container(border=True):
            st.markdown('**'+item['title']+'**');st.markdown(f"<p style='font-size:18px;font-weight:700;line-height:1.5'>{escape(item['value'])}</p>",unsafe_allow_html=True)
    figs=results_figures(w)
    left,right=st.columns(2)
    for col,i,key in [(left,0,'models'),(right,1,'quiet')]:
        with col.container(border=True):
            st.markdown('#### '+c['evidence_titles'][i]);st.plotly_chart(figs[key],width='stretch',key='d1r_result_'+key)
            st.caption(c['evidence_notes'][i]);st.write(c['findings'][i]['text'])
    with st.container(border=True):
        st.markdown('#### '+c['evidence_titles'][2]);st.plotly_chart(figs['auc'],width='stretch',key='d1r_result_auc')
        st.caption(c['evidence_notes'][2])
        st.caption(' / '.join(f"{label}: 증가 {g['diff']:+.4f} (95% 구간 {g['lo']:+.4f}~{g['hi']:+.4f})" for label,g in zip(['첫날 조건','첫날+2–7일 확산'],w['gain'])))
        st.write(c['findings'][2]['text'])
    st.caption(c['cohort_note']);st.warning(c['limits']);st.info(c['next'])


def render_data1(lang,ko):
    c,m,w=load_copy()
    st.markdown('### Data 1 · 초기 차트 반응과 이후 확산')
    page=st.radio('Data 1 분석 흐름',PAGES,horizontal=True,key='d1r_page')
    if page==PAGES[0]:render_overview(c,m)
    elif page==PAGES[1]:render_eda(c,lambda country:ko(str(country).upper()),lang)
    elif page==PAGES[2]:render_firstweek(c,w)
    elif page==PAGES[3]:render_results(c,w)
    elif page==PAGES[4]:
        st.caption('두 곡 비교는 EDA의 지속성과 확산에서 확인합니다. 아래는 전체 곡·음향 보조 분석이며 질문과 표본은 신곡 RQ1~3과 구분합니다.')
        render_existing_explorer(lang,ko)
    else:
        cat=pd.read_csv(ROOT/'figures.csv');section=st.selectbox('분석 묶음',cat.section.unique(),key='d1r_catalog_section')
        sub=cat.loc[cat.section.eq(section)].reset_index(drop=True)
        row=sub.iloc[st.selectbox('그림 선택',range(len(sub)),format_func=lambda i:sub.iloc[i]['title'],key='d1r_catalog_plot')]
        st.image(str(ROOT/'figures'/f'{row.id}.png'),caption=row.title,width='stretch')
        st.caption('원래 분석 그림 90개를 보존한 참고 자료입니다. 위 EDA 필터는 이 저장 그림을 변경하지 않습니다.')
        st.write(row.note)
