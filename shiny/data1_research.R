# Add research context around the existing team's RQ1-3; leave other tabs intact.
source('data1_story.R', local=TRUE, encoding='UTF-8')
data1_existing_ui <- data1_ui
data1_existing_server <- data1_server
.d1r_root <- normalizePath('data1_research',mustWork=TRUE)
d1r_read <- function(name) {
 con<-gzfile(file.path(.d1r_root,paste0(name,'.csv.gz')),'rt',encoding='UTF-8')
 on.exit(close(con));read.csv(con,stringsAsFactors=FALSE,check.names=FALSE)
}
D1R <- lapply(setNames(c('calendar','markets','rank_streams','early_bins','definitions','horizons','quality','normalization','longevity','initial_markets'),c('calendar','markets','rank_streams','early_bins','definitions','horizons','quality','normalization','longevity','initial_markets')),d1r_read)
D1R_META<-jsonlite::fromJSON(file.path(.d1r_root,'metadata.json'))
D1R_COPY<-jsonlite::fromJSON(file.path(.d1r_root,'content.json'),simplifyVector=FALSE)
D1R_FIGURES<-read.csv(file.path(.d1r_root,'figures.csv'),stringsAsFactors=FALSE)
addResourcePath('data1-reference',file.path(.d1r_root,'figures'))
d1r_ko<-function(x)ko(toupper(x))
d1r_choices<-setNames(sort(unique(D1R$calendar$country)),d1r_ko(sort(unique(D1R$calendar$country))))
d1r_calendar_subset<-function(countries,dates){
 x<-D1R$calendar
 if(!length(countries)||length(dates)!=2L||anyNA(as.Date(dates))||as.Date(dates[1])>as.Date(dates[2]))return(x[FALSE,])
 x[x$country%in%countries & as.Date(x$date)>=as.Date(dates[1]) & as.Date(x$date)<=as.Date(dates[2]),]
}
d1r_layout<-function(p,title='',y='')plotly::layout(p,title=list(text=title),paper_bgcolor='white',plot_bgcolor='white',
 font=list(color='#26312B'),margin=list(t=65,b=85,l=65,r=30),yaxis=list(title=y,gridcolor='#E5EAE7'),legend=list(orientation='h',y=-.2))
d1r_bar<-function(x,y,title,axis) d1r_layout(plot_ly(x=x,y=y,type='bar',marker=list(color='#14633F')),title,axis)
d1r_block<-function(title,...){div(class='d1r-card',h3(title),...)}

d1r_pair_ui<-function(){
 d1r_block('비슷하게 시작한 두 곡의 국가 진입 경로',
  p('기존 전체 곡 분석에서 고른 사례입니다. 두 곡 모두 첫날 미국 한 시장의 160위 아래에서 시작했지만 이후 경로는 달랐습니다. 대표 표본이나 전파의 인과 증거가 아닙니다.'),
  selectInput('d1r_pair','두 곡 고르기',setNames(seq_len(nrow(D1$pairs)),D1$pairs$label)),
  sliderInput('d1r_map_day','첫 진입 후 경과일 · 첫날 = 0',min=0,max=89,value=89,step=1),
  fluidRow(column(6,plotlyOutput('d1r_map_spread',height='380px')),column(6,plotlyOutput('d1r_map_stay',height='380px'))),
  plotlyOutput('d1r_pair_curve',height='350px'),
  helpText('별표는 최초 시장, 색 점은 해당 경과일까지 처음 진입한 시장입니다. 국가 차트 진입 기록이며 실제 청취자의 이동을 뜻하지 않습니다. 신곡 RQ 표본과 별도인 전체 곡 사례입니다.'))
}

data1_ui<-function(){
 c<-D1R_COPY;m<-D1R_META
 div(class='d1r-page',tags$style(HTML('
 .d1r-page{max-width:1080px;margin:0 auto;padding:32px 0 70px;color:#26312B}
 .d1r-page>.nav{margin:26px 0}.d1r-card{padding:26px 28px;margin:24px 0;border:1px solid #E5EAE7;border-radius:8px;background:#fff}
 .d1r-card h3{font-size:23px;margin-top:0}.d1r-card .help-block{margin:14px 0;color:#52685b}
 .d1r-route{padding:20px;background:#F4F8F5;border-radius:8px;min-height:170px}
 .d1r-value{color:#14633F;font-size:28px;font-weight:700}.d1r-page .nav-pills>li.active>a{background:#14633F}
 .d1r-page .nav-pills>li>a{color:#14633F}.d1r-page .nav-pills>li.active>a{color:white}
 .d1r-result-kpi{min-height:170px}.d1r-result-kpi .d1r-value{font-size:23px;overflow-wrap:anywhere}
 .d1r-cohort{padding:18px 22px;background:#F4F8F5;border-left:3px solid #A9CDB8;margin:20px 0}
 @media(max-width:700px){.d1r-page{padding:18px 12px}.d1r-card{padding:18px}.d1r-route{min-height:0;margin-bottom:12px}}
 ')),h3('Data 1 · 초기 차트 반응과 이후 확산'),
 tabsetPanel(id='d1r_page',type='pills',
 tabPanel('연구 개요',value='overview',h2(c$title),p(c$purpose),
  fluidRow(lapply(c$route,function(z)column(4,div(class='d1r-route',h4(z$title),p(z$text))))),
  fluidRow(lapply(list(c('원자료 기록',m$records),c('국가 차트 곡',m$tracks),c('90일 EDA 대상',m$eda_n),c('신곡 RQ 대상',m$firstweek_n)),function(z)column(3,d1r_block(z[1],div(class='d1r-value',fmt_int(as.numeric(z[2]))))))),
  div(class='d1r-cohort',c$cohort_note),
  tags$details(tags$summary('연구 배경과 비교 단위'),p('기존 요약 자료의 지속성·국가 수 비교를 출발점으로, 일별 자료에서 관측 조건과 초기 상태를 확인했습니다. 여기서는 현재 팀 앱의 첫 주 분석 RQ1~3을 유지합니다.'),p('한 행은 곡·시장·날짜의 차트 기록입니다. 같은 곡이 여러 시장에 있으면 행 수와 고유 곡 수가 달라집니다. Global은 국가 수에서 제외합니다.'))),
 tabPanel('EDA',value='eda',tabsetPanel(id='d1r_eda',
  tabPanel('데이터 관측',d1r_block('시장별로 정말 같은 차트를 관측했을까?',p(c$quality_why),
   fluidRow(column(7,selectizeInput('d1r_countries','표시할 시장 · 최대 8개',d1r_choices,c('us','gb','jp','vn'),multiple=TRUE,options=list(maxItems=8,plugins=list('remove_button')))),column(5,dateRangeInput('d1r_dates','관측 기간',start='2017-01-01',end='2018-12-31',min='2017-01-01',max='2018-12-31'))),
   actionButton('d1r_clear','전체 해제'),actionButton('d1r_reset','기본 4개 복원'),textOutput('d1r_calendar_meta'),uiOutput('d1r_calendar_ui'),
   helpText('국가·날짜는 이 차트만 변경합니다. 파란선은 실제 기록 수, 회색은 미관측, 점선은 200개입니다. 미관측을 0으로 채우거나 선으로 연결하지 않습니다.'))),
  tabPanel('시장 차이',d1r_block('같은 재생 수가 같은 인기일까?',p(c$market_why),
   selectizeInput('d1r_market','비교 시장',d1r_choices,c('us','gb','br','jp'),multiple=TRUE,options=list(maxItems=8,plugins=list('remove_button'))),
   radioButtons('d1r_metric','인기 지표',c('재생 수'='mean_streams','해당 차트 재생 점유율'='mean_share'),inline=TRUE),
   plotlyOutput('d1r_market_plot',height='420px'),helpText('2017–2018 시장×원래 순위별 평균. 시장 선택은 이 비교만 변경합니다. 기간 필터는 제공하지 않습니다.'),tableOutput('d1r_market_table'))),
  tabPanel('초기 인기',d1r_block('처음의 인기와 이후 성과는 어떻게 이어질까?',p(c$popularity_why),
   radioButtons('d1r_initial','초기 관측 기간',c('첫날'=1,'첫 7일'=7),inline=TRUE),
   fluidRow(column(6,plotlyOutput('d1r_pop_days',height='400px')),column(6,plotlyOutput('d1r_pop_markets',height='400px'))),textOutput('d1r_pop_meta'),
   helpText('전체 곡의 기술통계입니다. 첫날은 2–90일, 첫 7일은 8–90일의 성과로 미래 구간이 다릅니다. 신곡 첫 주 체류일의 조정 결과는 RQ1~3에서 확인합니다.'))),
  tabPanel('지속성과 확산',d1r_block('오래 남은 날과 새 나라 진입을 어떻게 셀까?',p(c$longevity_why),
   fluidRow(column(6,wellPanel('누적 등장일: 1·2·4·5일에 있으면 4일',br(),'최장 연속 등장일: 같은 예에서 2일 (가상 사례)')),column(6,wellPanel('첫날 2개국 → 90일 총 5개국이면 이후 추가 진입은 3개국입니다. (가상 사례)'))),
   plotlyOutput('d1r_longevity',height='420px'),helpText('동일 90일 EDA 표본 34,008곡. 총 시장은 첫 진입부터 90일까지, 추가 시장은 첫 7일 뒤 처음 진입한 시장입니다. 기간·정의가 다르며 인과효과가 아닙니다.'),
   tags$details(tags$summary('원자료 전체의 지속 기간 정의별 분포'),tableOutput('d1r_definitions'),helpText('전체 관측 기간의 고유 곡·곡×시장 단위별 정의입니다. 같은 90일 집단의 표가 아닙니다.'))),d1r_pair_ui(),div(class='d1r-cohort',c$pair_transition)))),
 tabPanel('RQ1 · RQ2 · RQ3',value='analysis',div(class='d1r-cohort',c$cohort_note),data1_existing_ui()),
 tabPanel('연구 결과',value='results',h2('데이터를 살펴본 뒤 무엇을 확인했을까?'),
  fluidRow(lapply(c$findings,function(z)column(4,div(class='d1r-card d1r-result-kpi',p(strong(z$title)),div(class='d1r-value',z$value))))),
  fluidRow(
   column(6,d1r_block(c$evidence_titles[[1]],plotlyOutput('d1r_result_models',height='350px'),helpText(c$evidence_notes[[1]]),p(c$findings[[1]]$text))),
   column(6,d1r_block(c$evidence_titles[[2]],plotlyOutput('d1r_result_quiet',height='350px'),helpText(c$evidence_notes[[2]]),p(c$findings[[2]]$text)))),
  d1r_block(c$evidence_titles[[3]],plotlyOutput('d1r_result_auc',height='310px'),helpText(c$evidence_notes[[3]]),
   helpText(paste(sprintf('%s: 증가 %+.4f (95%% 구간 %+.4f~%+.4f)',c('첫날 조건','첫날+2–7일 확산'),W$gain$diff,W$gain$lo,W$gain$hi),collapse=' / ')),p(c$findings[[3]]$text)),
  div(class='d1r-cohort',c$cohort_note),helpText(c$limits),p(c[["next"]])),
 tabPanel('전체 EDA 그림',value='figures',selectInput('d1r_fig_section','분석 묶음',unique(D1R_FIGURES$section)),
  selectInput('d1r_figure','그림 선택',choices=NULL),imageOutput('d1r_saved_figure',height='auto'),textOutput('d1r_figure_note'),
  helpText('원래 분석 그림 90개를 보존한 참고 자료입니다. EDA 필터는 저장 그림을 변경하지 않습니다.'))))
}

data1_server<-function(input,output,session){
 data1_existing_server(input,output,session)
 output$d1r_result_models<-renderPlotly({
  z<-W$models;d1_range(c('보정 전','첫날 조건 고려','아티스트 이력 추가','레이블 추가'),z$est,z$lo,z$hi,'%+.3f','','하루당 추가 국가 수')%>%
   layout(margin=list(t=30,b=65,l=10,r=25),yaxis=list(automargin=TRUE),font=list(color='#26312B'))
 })
 output$d1r_result_quiet<-renderPlotly({
  z<-rbind(W$models[4,c('est','lo','hi')],W$quiet_fit)
  labels<-sprintf('%s<br>%s곡',c('전체','첫 주 확산 없음'),fmt_int(c(W$n_same,W$n_quiet)))
  d1_range(labels,z$est,z$lo,z$hi,'%+.3f','','하루당 추가 국가 수')%>%
   layout(margin=list(t=30,b=65,l=10,r=25),yaxis=list(automargin=TRUE),font=list(color='#26312B'))
 })
 output$d1r_result_auc<-renderPlotly({
  labels<-c('첫날 조건','첫날 조건 + 2–7일 확산');y<-factor(labels,levels=rev(labels))
  before<-W$auc$auc[c(2,4)];after<-W$auc$auc[c(3,5)]
  hover<-sprintf('%s<br>증가 %+.4f<br>증가분 95%% 구간 %+.4f ~ %+.4f',labels,W$gain$diff,W$gain$lo,W$gain$hi)
  p<-plot_ly()
  for(i in 1:2)p<-add_segments(p,x=before[i],xend=after[i],y=y[i],yend=y[i],line=list(color='#A9CDB8',width=5),showlegend=FALSE,hoverinfo='skip')
  p<-p%>%add_trace(x=before,y=y,type='scatter',mode='markers+text',name='체류일 추가 전',marker=list(color='#697A70',symbol='circle',size=12),text=sprintf('%.3f',before),textposition='bottom center',hovertext=hover,hoverinfo='text+x')%>%
   add_trace(x=after,y=y,type='scatter',mode='markers+text',name='체류일 추가',marker=list(color='#14633F',symbol='diamond',size=13),text=sprintf('%.3f',after),textposition='top center',hovertext=hover,hoverinfo='text+x')
  d1r_layout(p)%>%layout(margin=list(t=25,b=85,l=10,r=35),xaxis=list(title='ROC-AUC · 높을수록 순위 구분 능력이 좋음',range=c(min(before)-.02,max(after)+.025)),yaxis=list(automargin=TRUE))
 })
 calendar<-reactive(d1r_calendar_subset(input$d1r_countries,input$d1r_dates))
 observeEvent(input$d1r_clear,updateSelectizeInput(session,'d1r_countries',selected=character()))
 observeEvent(input$d1r_reset,updateSelectizeInput(session,'d1r_countries',selected=c('us','gb','jp','vn')))
 output$d1r_calendar_meta<-renderText({x<-calendar();sprintf('표시 시장 %d · 시장×날짜 %s · 관측 시장일 %s',length(unique(x$country)),fmt_int(nrow(x)),fmt_int(sum(x$chart_observed)))})
 output$d1r_calendar_ui<-renderUI(plotlyOutput('d1r_calendar',height=paste0(max(400,160*length(input$d1r_countries)),'px')))
 output$d1r_calendar<-renderPlotly({
  x<-calendar();validate(need(nrow(x)>0,'비교할 국가와 올바른 날짜 범위를 선택해 주세요.'))
  cc<-intersect(input$d1r_countries,unique(x$country))
  plots<-lapply(cc,function(country){
   z<-x[x$country==country,];z<-z[order(z$date),];z$value<-ifelse(z$chart_observed,z$rows,NA_real_)
   missing<-!z$chart_observed;g<-cumsum(c(TRUE,diff(as.integer(missing))!=0 | diff(as.numeric(as.Date(z$date)))!=1))
   shapes<-list(list(type='line',xref='paper',x0=0,x1=1,y0=200,y1=200,line=list(dash='dot',color='#9AA4AA')))
   for(i in split(seq_len(nrow(z)),g)){if(missing[i[1]])shapes[[length(shapes)+1]]<-list(type='rect',x0=z$date[min(i)],x1=as.character(as.Date(z$date[max(i)])+1),y0=0,y1=210,fillcolor='#D5D9DE',opacity=.65,line=list(width=0),layer='below')}
   plot_ly(x=as.Date(z$date),y=z$value,type='scatter',mode='lines',name=d1r_ko(country),line=list(color='#3569A8',width=2),connectgaps=FALSE,showlegend=FALSE)%>%
    layout(xaxis=list(type='date',dtick='M6',tickformat='%Y-%m'),yaxis=list(range=c(0,210),title=d1r_ko(country)),shapes=shapes)
  })
  d1r_layout(subplot(plots,nrows=length(plots),shareX=TRUE,titleY=TRUE,margin=.05),'일별 차트 기록 수',d1r_ko(cc[1]))
 })
 market<-reactive({D1R$rank_streams[D1R$rank_streams$country%in%input$d1r_market,]})
 output$d1r_market_plot<-renderPlotly({x<-market();validate(need(nrow(x)>0,'비교 시장을 하나 이상 선택해 주세요.'));req(input$d1r_metric)
  p<-plot_ly();for(cc in unique(x$country)){z<-x[x$country==cc,];z<-z[order(z$rank),];p<-add_trace(p,x=z$rank,y=z[[input$d1r_metric]],type='scatter',mode='lines',name=d1r_ko(cc))}
  d1r_layout(p,'순위별 평균 인기',if(input$d1r_metric=='mean_share')'해당 차트 재생 점유율' else '재생 수')
 })
 output$d1r_market_table<-renderTable({z<-D1R$markets[D1R$markets$country%in%input$d1r_market,];data.frame(시장=d1r_ko(z$country),고유곡=z$unique_tracks,관측일=z$observed_days,최소기록=z$min_daily_rows,최대기록=z$max_daily_rows)})
 early<-reactive({req(input$d1r_initial);x<-D1R$early_bins;x<-x[x$observation_days==as.integer(input$d1r_initial),];x[order(x$popularity_bin),]})
 for(key in c('days','markets'))local({k<-key;output[[paste0('d1r_pop_',k)]]<-renderPlotly({x<-early();col<-if(k=='days')'mean_future_days' else 'mean_future_markets';label<-if(k=='days')'이후 고유 등장일' else '이후 추가 시장 수';p<-plot_ly(x=x$popularity_bin,y=x[[col]],type='scatter',mode='lines+markers',line=list(color='#14633F'),text=paste('곡 수',x$n),hoverinfo='x+y+text');d1r_layout(p,label,label)%>%layout(xaxis=list(title='상대 순위 구간 · 0에 가까울수록 상위'))})})
 output$d1r_pop_meta<-renderText({x<-early();paste('동일 90일 EDA 표본',fmt_int(sum(x$n)),'곡 · 곡별 초기 상대 순위 구간의 평균')})
 output$d1r_longevity<-renderPlotly({z<-D1R$longevity;d1r_layout(plot_ly(x=z$group,y=z$mean_total_markets,type='bar',name='90일 총 진입 시장',marker=list(color='#A9CDB8'))%>%add_bars(y=z$mean_new8_90,name='8–90일 추가 시장',marker=list(color='#14633F'))%>%layout(barmode='group'),'같은 90일에서 활동일별 서로 다른 성과','평균 시장 수')})
 pair<-reactive({req(input$d1r_pair);i<-as.integer(input$d1r_pair);req(i%in%seq_len(nrow(D1$pairs)));D1$pairs[i,]})
 for(kind in c('spread','stay'))local({k<-kind;output[[paste0('d1r_map_',k)]]<-renderPlotly({
  pr<-pair();req(input$d1r_map_day);song<-D1$songs[D1$songs$id==pr[[k]],];e<-D1$entries[D1$entries$song_id==song$id & D1$entries$lag_day<=input$d1r_map_day,]
  origin<-e[e$lag_day==0,];later<-e[e$lag_day>0,]
  p<-plot_ly(type='scattergeo',mode='markers',locations=unname(iso3_of[later$country]),locationmode='ISO-3',marker=list(size=9,color=if(k=='spread')'#14633F' else '#E3A21A'),text=paste(ko(later$country),later$lag_day,'일째'),hoverinfo='text',showlegend=FALSE)%>%
   add_trace(type='scattergeo',mode='markers',locations=unname(iso3_of[origin$country]),locationmode='ISO-3',marker=list(size=15,color='#26312B',symbol='star'),text=paste(ko(origin$country),'첫날'),hoverinfo='text',showlegend=FALSE)
  d1r_layout(p,paste(song$title,'·',song$artist))%>%layout(geo=GEO_LAYOUT)
 })})
 output$d1r_pair_curve<-renderPlotly({pr<-pair();req(input$d1r_map_day);p<-plot_ly()
  for(k in c('spread','stay')){song<-D1$songs[D1$songs$id==pr[[k]],];e<-D1$entries[D1$entries$song_id==song$id,];days<-0:89;counts<-vapply(days,function(d)sum(e$lag_day<=d),integer(1));p<-add_trace(p,x=days,y=counts,type='scatter',mode='lines',name=song$title,line=list(color=if(k=='spread')'#14633F' else '#E3A21A'))}
  d1r_layout(p,'두 곡의 누적 진입 시장 수','시장 수')%>%layout(xaxis=list(title='첫 진입 후 경과일 · 첫날 = 0'),shapes=list(list(type='line',x0=input$d1r_map_day,x1=input$d1r_map_day,yref='paper',y0=0,y1=1,line=list(dash='dot',color='#888'))))
 })
 output$d1r_definitions<-renderTable(D1R$definitions)
 observeEvent(input$d1r_fig_section,{z<-D1R_FIGURES[D1R_FIGURES$section==input$d1r_fig_section,];updateSelectInput(session,'d1r_figure',choices=setNames(z$id,z$title),selected=z$id[1])})
 figure<-reactive({req(input$d1r_figure);z<-D1R_FIGURES[D1R_FIGURES$id==input$d1r_figure,];req(nrow(z)==1);z})
 output$d1r_saved_figure<-renderImage({z<-figure();list(src=file.path(.d1r_root,'figures',paste0(z$id,'.png')),contentType='image/png',alt=z$title,width='100%')},deleteFile=FALSE)
 output$d1r_figure_note<-renderText({z<-figure();paste(z$title,z$note,sep=' · ')})
}
