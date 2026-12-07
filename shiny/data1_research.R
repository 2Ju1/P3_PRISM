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
 d1r_block('Two Songs, Similar Starts, Different Journeys',
  p('Same starting market, below rank 160 on day one. Different later country reach.'),
  selectInput('d1r_pair','Choose a track pair',setNames(seq_len(nrow(D1$pairs)),D1$pairs$label)),
  sliderInput('d1r_map_day','Days since first entry · Day one = 0',min=0,max=89,value=89,step=1),
  fluidRow(column(6,plotlyOutput('d1r_map_spread',height='380px')),column(6,plotlyOutput('d1r_map_stay',height='380px'))),
  plotlyOutput('d1r_pair_curve',height='350px'),
  tags$details(tags$summary('About these examples'),p('Illustrative all-track cases, separate from the new-release RQ cohort. Stars mark initial markets; dots mark later chart entries, not listener movements. These examples do not establish causation.')))
}

source('data1_journey.R',local=TRUE,encoding='UTF-8')
source('data1_english.R',local=TRUE,encoding='UTF-8')

data1_ui<-function(){
 c<-D1R_EN$copy;m<-D1R_META
 div(class='d1r-page',tags$style(HTML('
 .d1r-page{max-width:1080px;margin:0 auto;padding:32px 0 70px;color:#26312B}
 .d1r-page #d1r_page{margin:26px 0}.d1r-page #d1r_page>li>a{padding:10px 15px}
 .d1r-page .d1r-flow{display:flex;flex-wrap:wrap;gap:12px;margin:22px 0}
 .d1r-page .d1r-step{flex:1;min-width:145px;padding:16px 18px;background:#F4F8F5;border-radius:8px}
 .d1r-page .d1r-next{margin:22px 0;padding:18px 22px;background:#F4F8F5;color:#14633F}
 .d1r-page .d1r-days{display:flex;flex-wrap:wrap;gap:8px}.d1r-page .d1r-day{padding:14px;border-radius:4px;background:#EDF0ED}.d1r-page .d1r-day.on{background:#14633F;color:white}
 .d1r-page .d1r-stat{padding:22px 18px;margin:18px 0;border:1px solid #E5EAE7;border-radius:8px;background:#fff}.d1r-page table{width:100%}
 .d1r-page .d1r-card{padding:26px 28px;margin:24px 0;border:1px solid #E5EAE7;border-radius:8px;background:#fff}
 .d1r-page .d1r-card h3{font-size:23px;margin-top:0}.d1r-page .d1r-card .help-block{margin:14px 0;color:#52685b}
 .d1r-page .d1r-eda-route{display:flex;flex-wrap:wrap;gap:8px 18px;padding:16px 0 22px;color:#52685B;font-size:13px}.d1r-eda-route strong{flex-basis:100%;color:#26312B}
 .d1r-page .d1r-eda-lead{color:#52685B;margin:0 0 24px;font-size:16px;max-width:760px}
 .d1r-page .d1r-eda-message{display:flex;flex-direction:column;gap:6px;padding:16px 20px;border-left:3px solid #14633F;background:#F4F8F5;margin:16px 0}
 .d1r-page .d1r-eda-detail{border-top:1px solid #E5EAE7;margin-top:22px;padding-top:16px;color:#52685B}.d1r-eda-detail>summary{cursor:pointer;font-weight:600;color:#14633F;margin-bottom:16px}.d1r-case-study{padding:22px 28px;border:1px solid #E5EAE7;border-radius:8px}
 .d1r-page .d1r-value{color:#14633F;font-size:28px;font-weight:700}
 .d1r-page .nav-pills>li>a{color:#14633F}.d1r-page .nav-pills>li.active>a{background:#14633F;color:white}
 .d1r-page .d1r-result-tag{display:inline-block;font-size:12px;line-height:1.5;background:#F4F8F5;color:#52685B;padding:6px 9px;border-radius:5px}
 .d1r-page .d1r-results-takeaway{display:flex;flex-wrap:wrap;gap:10px 24px;padding:18px 22px;background:#F4F8F5;border-left:3px solid #14633F;margin-top:22px}.d1r-results-takeaway strong{flex-basis:100%;font-size:18px}.d1r-results-takeaway span{font-size:13px}.d1r-page .d1r-result-caution{font-size:12px;color:#52685B;margin:12px 0 24px}
 .d1r-page .d1r-finding-row{display:grid;grid-template-columns:minmax(220px, .9fr) minmax(0,1.8fr);gap:24px;align-items:center;margin:16px 0;padding:22px 24px}
 .d1r-page .d1r-finding-summary h3{font-size:21px;line-height:1.3;margin:8px 0 14px}.d1r-page .d1r-rq-label{font-size:12px;letter-spacing:.06em;color:#52685B;font-weight:700}
 .d1r-page .d1r-finding-number{font-size:29px;font-weight:700;color:#14633F;line-height:1.25}.d1r-page .d1r-finding-unit{display:block;font-size:12px;color:#52685B;margin:5px 0 14px}.d1r-page .d1r-finding-summary p{font-size:14px;line-height:1.5;margin:0}.d1r-finding-chart{min-width:0}
 @media(max-width:760px){.d1r-page .d1r-finding-row{grid-template-columns:1fr;gap:12px}}
 .d1r-page .d1r-result-kpi{min-height:170px}.d1r-page .d1r-result-kpi .d1r-value{font-size:23px;overflow-wrap:anywhere}
 .d1r-page .d1r-cohort{padding:18px 22px;background:#F4F8F5;border-left:3px solid #A9CDB8;margin:20px 0}
 @media(max-width:700px){.d1r-page{padding:18px 12px}.d1r-page .d1r-card{padding:18px}.d1r-page .d1r-stat{margin:8px 0}}
 ')),h3('Data 1 · Early Chart Behaviour and Later Diffusion'),
 tabsetPanel(id='d1r_page',type='pills',selected='eda',
 tabPanel('EDA',value='eda',
 div(class='d1r-eda-route',strong('Before testing persistence and diffusion'),
  span('1 · Check coverage'),span('2 · Compare markets'),span('3 · Separate early and later'),span('4 · Distinguish staying from spreading')),
 tabsetPanel(id='d1r_eda',
  tabPanel('Data Coverage',d1r_block('1 · Missing chart data is not a track leaving the chart',
   p(class='d1r-eda-lead','Check which days were observed before counting how long a track stayed.'),
   fluidRow(column(7,selectizeInput('d1r_countries','Markets to display · Up to 8',d1r_choices,c('us','gb','jp','vn'),multiple=TRUE,options=list(maxItems=8,plugins=list('remove_button')))),column(5,dateRangeInput('d1r_dates','Observation period',start='2017-01-01',end='2018-12-31',min='2017-01-01',max='2018-12-31',language='en'))),
   actionButton('d1r_clear','Clear selection'),actionButton('d1r_reset','Restore default markets'),
   uiOutput('d1r_calendar_ui'),
   div(class='d1r-eda-message',strong('Read the gaps correctly'),span('Blue = observed entries · Grey = unobserved days · Dotted line = 200 entries')),
   tags$details(class='d1r-eda-detail',tags$summary('Method & selected sample'),textOutput('d1r_calendar_meta'),d1r_coverage_demo(),
    p('Market and date filters affect this chart only. Missing days are not filled with zero or connected by lines.')))),
  tabPanel('Market Differences',d1r_block('2 · The same stream count can mean different things across markets',
   p(class='d1r-eda-lead','Switch between absolute streams and a track’s share of its daily chart.'),
   selectizeInput('d1r_market','Markets to compare',d1r_choices,c('us','gb','br','jp'),multiple=TRUE,options=list(maxItems=8,plugins=list('remove_button'))),
   radioButtons('d1r_metric','Popularity measure',c('Streams'='mean_streams','Share of chart streams'='mean_share'),inline=TRUE),
   plotlyOutput('d1r_market_plot',height='420px'),
   div(class='d1r-eda-message',strong('Why this matters for RQ1'),span('Starting popularity and the initial market need to be considered together.')),
   tags$details(class='d1r-eda-detail',tags$summary('Method & market summary'),
    p('2017–2018 averages by market and original chart rank. Only the market and measure controls apply; there is no date filter for these aggregates. RQ1 uses log(first-day streams) and initial-market fixed effects, not chart share.'),tableOutput('d1r_market_table')))),
  tabPanel('Early Popularity',d1r_block('3 · A strong start: longer chart activity, or wider reach?',
   p(class='d1r-eda-lead','Compare two later outcomes against the same early popularity measure.'),
   radioButtons('d1r_initial','Early observation window',c('Day one'=1,'First seven days'=7),inline=TRUE),
   fluidRow(column(6,plotlyOutput('d1r_pop_days',height='360px')),column(6,plotlyOutput('d1r_pop_markets',height='360px'))),
   uiOutput('d1r_early_message'),
   tags$details(class='d1r-eda-detail',tags$summary('Method & observation windows'),textOutput('d1r_pop_meta'),d1r_timeline(),
    p('Means within relative-rank bins; closer to 0 means a higher rank. Day-one inputs precede days 2–90 outcomes; first-week inputs precede days 8–90 outcomes. Windows differ. These are descriptive all-track summaries, separate from adjusted new-release RQ1–3.')))),
  tabPanel('Longevity & Spread',d1r_block('4 · Staying on a chart and reaching new countries are different outcomes',
   p(class='d1r-eda-lead','Separate total country reach from countries entered after the first week.'),
   plotlyOutput('d1r_longevity',height='400px'),
   div(class='d1r-eda-message',strong('The question for RQ1–3'),span('Does first-week persistence tell us about later diffusion beyond the starting conditions?')),
   tags$details(class='d1r-eda-detail',tags$summary('Method & definitions'),
    p('34,008 tracks with a common 90-day follow-up. Total reach includes countries entered by day 90; later reach includes countries first entered on days 8–90. This descriptive comparison is not causal.'),d1r_duration_demo(),tableOutput('d1r_definitions'),
    p('The definitions table uses the full observed data, rather than only the common 90-day cohort.')),
   tags$details(class='d1r-eda-detail',tags$summary('Supporting comparison · Mean and median country reach'),
    plotlyOutput('d1r_recon',height='350px'),tableOutput('d1r_recon_table'),helpText(D1R_EN$eda[[4]]$finding))),
   tags$details(class='d1r-eda-detail d1r-case-study',tags$summary('Explore two songs · Similar starts, different journeys'),d1r_pair_ui(),p(c$pair_transition))))),
 tabPanel('RQ1 · RQ2 · RQ3',value='analysis',d1r_rq_ui()),
 tabPanel('Audio Features',value='audio',d1r_audio_ui()),
 tabPanel('Research Findings',value='results',
  h2('What Did We Find?'),
  div(class='d1r-findings-list',
   div(class='d1r-card d1r-finding-row',
    div(class='d1r-finding-summary',span(class='d1r-rq-label','RQ1 · ADJUSTMENT'),
     h3('The association remains'),
     div(class='d1r-finding-number',sprintf('%+.3f',W$models$est[4])),
     span(class='d1r-finding-unit','additional countries per extra first-week day'),
     span(class='d1r-result-tag','Starting conditions + artist + label')),
    div(class='d1r-finding-chart',plotlyOutput('d1r_result_models',height='260px'))),
   div(class='d1r-card d1r-finding-row',
    div(class='d1r-finding-summary',span(class='d1r-rq-label','RQ2 · SUBGROUP CHECK'),
     h3('Smaller without early diffusion'),
     div(class='d1r-finding-number',sprintf('%+.3f',W$quiet_fit$est)),
     span(class='d1r-finding-unit','additional countries per extra first-week day'),
     span(class='d1r-result-tag','Separate subgroup · No new entry on days 2–7')),
    div(class='d1r-finding-chart',plotlyOutput('d1r_result_quiet',height='260px'))),
   div(class='d1r-card d1r-finding-row',
    div(class='d1r-finding-summary',span(class='d1r-rq-label','RQ3 · PREDICTION'),
     h3('A modest predictive gain'),
     div(class='d1r-finding-number',sprintf('%+.3f AUC',W$gain$diff[1])),
     span(class='d1r-finding-unit','when added to day-one information'),
     span(class='d1r-result-tag','Artist-grouped cross-validation')),
    div(class='d1r-finding-chart',plotlyOutput('d1r_result_auc',height='260px')))),
  div(class='d1r-results-takeaway',strong('Persistence adds information'),
   span('RQ1 · Association remains'),span('RQ2 · Smaller in the subgroup'),span('RQ3 · Modest prediction gain')),
  div(class='d1r-result-caution','Association ≠ causation · AUC ≠ classification accuracy'),
  tags$details(class='d1r-eda-detail',tags$summary('Interpretation & prediction uncertainty'),
   p(c$findings[[1]]$text),p(c$findings[[2]]$text),p(c$findings[[3]]$text)),
  d1r_findings_end())))
}

data1_server<-function(input,output,session){
 data1_existing_server(input,output,session)
 d1r_journey_server(input,output,session)
 output$d1r_recon_table<-renderTable(data.frame(Activity_days=W$recon$duration_group,Tracks=W$recon$tracks,Mean_countries=round(W$recon$mean_markets,2),Median_countries=W$recon$median_markets))
 output$d1r_recon<-renderPlotly({
  r<-W$recon;groups<-paste(c('1–7','8–30','31–60','61–90'),'days');x<-factor(groups,levels=groups)
  d1r_layout(plot_ly(x=x,y=r$mean_markets,type='bar',name='Mean',marker=list(color=D1_SPREAD),text=sprintf('%.1f',r$mean_markets),textposition='outside',cliponaxis=FALSE,
   hovertext=sprintf('%s<br>Mean %.2f countries<br>%s tracks',groups,r$mean_markets,fmt_int(r$tracks)),hoverinfo='text')%>%
   add_bars(y=r$median_markets,name='Median',marker=list(color='#A9CDB8'),text=sprintf('%g',r$median_markets),hovertext=sprintf('%s<br>Median %g country',groups,r$median_markets),hoverinfo='text')%>%
   layout(barmode='group',xaxis=list(title='Unique active chart days within 90 days',categoryorder='array',categoryarray=groups),yaxis=list(range=c(0,1.2*max(r$mean_markets)))),
   'Country reach by chart-activity group · 34,008 tracks','Countries entered within 90 days')
 })
 output$d1r_result_models<-renderPlotly({
  z<-W$models;d1r_en_range(c('Unadjusted','Day-one conditions','Artist history added','Label added'),z$est,z$lo,z$hi,'%+.3f','','Additional countries per extra first-week day')%>%
   layout(margin=list(t=30,b=65,l=10,r=25),yaxis=list(automargin=TRUE),font=list(color='#26312B'))
 })
 output$d1r_result_quiet<-renderPlotly({
  z<-rbind(W$models[4,c('est','lo','hi')],W$quiet_fit)
  labels<-sprintf('%s<br>%s tracks',c('All adjusted tracks','No early diffusion'),fmt_int(c(W$n_same,W$n_quiet)))
  d1r_en_range(labels,z$est,z$lo,z$hi,'%+.3f','','Additional countries per extra first-week day')%>%
   layout(margin=list(t=30,b=65,l=10,r=25),yaxis=list(automargin=TRUE),font=list(color='#26312B'))
 })
 output$d1r_result_auc<-renderPlotly({
  labels<-c('Day one','Day one + early diffusion');y<-factor(labels,levels=rev(labels))
  before<-W$auc$auc[c(2,4)];after<-W$auc$auc[c(3,5)]
  hover<-sprintf('%s<br>AUC gain %+.4f<br>95%% CI for the gain: %+.4f to %+.4f',labels,W$gain$diff,W$gain$lo,W$gain$hi)
  p<-plot_ly()
  for(i in 1:2)p<-add_segments(p,x=before[i],xend=after[i],y=y[i],yend=y[i],line=list(color='#A9CDB8',width=5),showlegend=FALSE,hoverinfo='skip')
  p<-p%>%add_trace(x=before,y=y,type='scatter',mode='markers+text',name='Before adding persistence',marker=list(color='#697A70',symbol='circle',size=12),text=sprintf('%.3f',before),textposition='bottom center',hovertext=hover,hoverinfo='text+x')%>%
   add_trace(x=after,y=y,type='scatter',mode='markers+text',name='With first-week persistence',marker=list(color='#14633F',symbol='diamond',size=13),text=sprintf('%.3f',after),textposition='top center',hovertext=hover,hoverinfo='text+x')
  d1r_layout(p)%>%layout(margin=list(t=20,b=85,l=10,r=25),legend=list(orientation='h',y=-.45,font=list(size=10)),xaxis=list(title='ROC-AUC · Ranking ability',range=c(min(before)-.02,max(after)+.025)),yaxis=list(automargin=TRUE,range=c(-.5,1.5),autorange=FALSE))
 })
 calendar<-reactive(d1r_calendar_subset(input$d1r_countries,input$d1r_dates))
 observeEvent(input$d1r_clear,updateSelectizeInput(session,'d1r_countries',selected=character()))
 observeEvent(input$d1r_reset,updateSelectizeInput(session,'d1r_countries',selected=c('us','gb','jp','vn')))
 output$d1r_calendar_meta<-renderText({x<-calendar();sprintf('Selected markets: %d · Market–days: %s · Observed market–days: %s',length(unique(x$country)),fmt_int(nrow(x)),fmt_int(sum(x$chart_observed)))})
 output$d1r_calendar_ui<-renderUI(plotlyOutput('d1r_calendar',height=paste0(max(400,160*length(input$d1r_countries)),'px')))
 output$d1r_calendar<-renderPlotly({
  x<-calendar();validate(need(nrow(x)>0,'Select at least one market and a valid date range.'))
  cc<-intersect(input$d1r_countries,unique(x$country))
  plots<-lapply(cc,function(country){
   z<-x[x$country==country,];z<-z[order(z$date),];z$value<-ifelse(z$chart_observed,z$rows,NA_real_)
   missing<-!z$chart_observed;g<-cumsum(c(TRUE,diff(as.integer(missing))!=0 | diff(as.numeric(as.Date(z$date)))!=1))
   shapes<-list(list(type='line',xref='paper',x0=0,x1=1,y0=200,y1=200,line=list(dash='dot',color='#9AA4AA')))
   for(i in split(seq_len(nrow(z)),g)){if(missing[i[1]])shapes[[length(shapes)+1]]<-list(type='rect',x0=z$date[min(i)],x1=as.character(as.Date(z$date[max(i)])+1),y0=0,y1=210,fillcolor='#D5D9DE',opacity=.65,line=list(width=0),layer='below')}
   plot_ly(x=as.Date(z$date),y=z$value,type='scatter',mode='lines',name=d1r_ko(country),line=list(color='#3569A8',width=2),connectgaps=FALSE,showlegend=FALSE)%>%
    layout(xaxis=list(type='date',dtick='M6',tickformat='%Y-%m'),yaxis=list(range=c(0,210),title=d1r_ko(country)),shapes=shapes)
  })
  d1r_layout(subplot(plots,nrows=length(plots),shareX=TRUE,titleY=TRUE,margin=.05),'Daily chart entries',d1r_ko(cc[1]))
 })
 market<-reactive({D1R$rank_streams[D1R$rank_streams$country%in%input$d1r_market,]})
 output$d1r_market_plot<-renderPlotly({x<-market();validate(need(nrow(x)>0,'Select at least one market to compare.'));req(input$d1r_metric)
  p<-plot_ly();for(cc in unique(x$country)){z<-x[x$country==cc,];z<-z[order(z$rank),];p<-add_trace(p,x=z$rank,y=z[[input$d1r_metric]],type='scatter',mode='lines',name=d1r_ko(cc))}
  d1r_layout(p,'Average popularity by original chart rank',if(input$d1r_metric=='mean_share')'Share of chart streams' else 'Streams')%>%layout(xaxis=list(title='Original chart rank'))
 })
 output$d1r_market_table<-renderTable({z<-D1R$markets[D1R$markets$country%in%input$d1r_market,];data.frame(Market=d1r_country(z$country),Tracks=z$unique_tracks,Observed_days=z$observed_days,Min_daily_entries=z$min_daily_rows,Max_daily_entries=z$max_daily_rows)})
 early<-reactive({req(input$d1r_initial);x<-D1R$early_bins;x<-x[x$observation_days==as.integer(input$d1r_initial),];x[order(x$popularity_bin),]})
 for(key in c('days','markets'))local({k<-key;output[[paste0('d1r_pop_',k)]]<-renderPlotly({x<-early();col<-if(k=='days')'mean_future_days' else 'mean_future_markets';label<-if(k=='days')'Later unique active days' else 'Later new countries';p<-plot_ly(x=x$popularity_bin,y=x[[col]],type='scatter',mode='lines+markers',line=list(color='#14633F'),text=paste('Tracks:',x$n),hoverinfo='x+y+text');d1r_layout(p,label,label)%>%layout(xaxis=list(title='Relative-rank bin · Closer to 0 means a higher rank'))})})
 output$d1r_early_message<-renderUI({
  x<-early();best<-x[which.min(x$popularity_bin),];weak<-x[which.max(x$popularity_bin),];peak<-x[which.max(x$mean_future_markets),]
  div(class='d1r-eda-message',strong('A stronger start does not guarantee the widest reach'),
   span(sprintf('Highest-rank bin: %.1f later active days; lowest-rank bin: %.1f. Mean new-country reach peaks at relative-rank bin %.1f.',best$mean_future_days,weak$mean_future_days,peak$popularity_bin)))
 })
 output$d1r_pop_meta<-renderText({x<-early();paste('Common 90-day EDA cohort:',fmt_int(sum(x$n)),'tracks · Means within early relative-rank bins')})
 output$d1r_longevity<-renderPlotly({z<-D1R$longevity;z$group<-sub('일',' days',z$group,fixed=TRUE);d1r_layout(plot_ly(x=z$group,y=z$mean_total_markets,type='bar',name='Total countries within 90 days',marker=list(color='#A9CDB8'))%>%add_bars(y=z$mean_new8_90,name='New countries on days 8–90',marker=list(color='#14633F'))%>%layout(barmode='group',xaxis=list(categoryorder='array',categoryarray=z$group)),'Different reach measures over the same 90-day follow-up','Mean number of countries')})
 pair<-reactive({req(input$d1r_pair);i<-as.integer(input$d1r_pair);req(i%in%seq_len(nrow(D1$pairs)));D1$pairs[i,]})
 for(kind in c('spread','stay'))local({k<-kind;output[[paste0('d1r_map_',k)]]<-renderPlotly({
  pr<-pair();req(input$d1r_map_day);song<-D1$songs[D1$songs$id==pr[[k]],];e<-D1$entries[D1$entries$song_id==song$id & D1$entries$lag_day<=input$d1r_map_day,]
  origin<-e[e$lag_day==0,];later<-e[e$lag_day>0,]
  p<-plot_ly(type='scattergeo',mode='markers',locations=unname(iso3_of[later$country]),locationmode='ISO-3',marker=list(size=9,color=if(k=='spread')'#14633F' else '#E3A21A'),text=paste(d1r_country(later$country),'· Day',later$lag_day,'since first entry'),hoverinfo='text',showlegend=FALSE)%>%
   add_trace(type='scattergeo',mode='markers',locations=unname(iso3_of[origin$country]),locationmode='ISO-3',marker=list(size=15,color='#26312B',symbol='star'),text=paste(d1r_country(origin$country),'· First day'),hoverinfo='text',showlegend=FALSE)
  d1r_layout(p,paste(song$title,'·',song$artist))%>%layout(geo=GEO_LAYOUT)
 })})
 output$d1r_pair_curve<-renderPlotly({pr<-pair();req(input$d1r_map_day);p<-plot_ly()
  for(k in c('spread','stay')){song<-D1$songs[D1$songs$id==pr[[k]],];e<-D1$entries[D1$entries$song_id==song$id,];days<-0:89;counts<-vapply(days,function(d)sum(e$lag_day<=d),integer(1));p<-add_trace(p,x=days,y=counts,type='scatter',mode='lines',name=song$title,line=list(color=if(k=='spread')'#14633F' else '#E3A21A'))}
  d1r_layout(p,'Cumulative country reach of the two tracks','Number of countries')%>%layout(xaxis=list(title='Days since first entry · Day one = 0'),shapes=list(list(type='line',x0=input$d1r_map_day,x1=input$d1r_map_day,yref='paper',y0=0,y1=1,line=list(dash='dot',color='#888'))))
 })
 output$d1r_definitions<-renderTable({z<-D1R$definitions;z$definition<-c('Unique active days per track','Calendar span from first to last appearance','Longest consecutive spell in one market','Active days per track–market pair','Market-days summed across countries');names(z)<-c('Definition','Records','Minimum','Median','P90','Maximum');z})
}
