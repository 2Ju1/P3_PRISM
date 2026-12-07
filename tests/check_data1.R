# Run from repository root. No regression/PCA analysis refits in this test.
setwd('shiny')
library(shiny);library(plotly)
n<-read.csv('analysis_data/02_derived/migration_network/app_support/market_names_ko.csv')
ko<-function(x){r<-n$name_ko[match(x,n$market)];ifelse(is.na(r),x,r)}
fmt_int<-function(x)formatC(round(x),format='f',digits=0,big.mark=',')
bridge<-function(...)div(...)
mc<-read.csv('analysis_data/02_derived/migration_network/matched_markets.csv')
iso3_of<-setNames(mc$migration_iso3,mc$spotify_iso2)
GEO_LAYOUT<-list(showland=TRUE,projection=list(type='natural earth'))
source('data1_research.R',encoding='UTF-8')
stopifnot(D1R_META$eda_n==34008L,W$n==12788L,W$n_same==11632L,
 sum(D1R$longevity$n)==34008L,
 length(unique(D1R$calendar$country))==59L,
 sum(D1R$early_bins$n[D1R$early_bins$observation_days==1])==34008L)
stopifnot(nrow(d1r_calendar_subset(character(),as.Date(c('2017-01-01','2018-12-31'))))==0L)
x<-d1r_calendar_subset(c('us','gb'),as.Date(c('2017-01-01','2018-12-31')))
stopifnot(nrow(x)==1460L,setequal(x$country,c('us','gb')))
x<-d1r_calendar_subset('vn',as.Date(c('2017-01-01','2017-01-10')))
stopifnot(nrow(x)==10L,!any(x$chart_observed))
html<-htmltools::renderTags(data1_ui())$html
for(s in c('EDA','RQ1 · RQ2 · RQ3','Audio Features','Research Findings','RQ1','d1w_group_mean','di_global_forest','d1r_calendar','d1r_pop_days','d1r_result_models','d1r_result_quiet','d1r_result_auc'))stopifnot(grepl(s,html,fixed=TRUE))
# Outcome-selected pair examples are archived, not part of the main research UI.
position<-function(marker)max(gregexpr(marker,html,fixed=TRUE)[[1]])
stopifnot(!grepl('data-value="maps"',html,fixed=TRUE),
 !grepl('id="d1r_pair"',html,fixed=TRUE),!grepl('Two Songs, Similar Starts',html,fixed=TRUE),
 grepl('id="d1r_rq_next"',html,fixed=TRUE))
ids<-regmatches(html,gregexpr(' id="[^"]+"',html))[[1]]
stopifnot(!anyDuplicated(ids))
D1R_FIGURES<-read.csv('data1_research/figures.csv')
stopifnot(!grepl('전체 EDA 그림',html,fixed=TRUE),!grepl('d1r_saved_figure',html,fixed=TRUE))
stopifnot(nrow(D1R_FIGURES)==90L,all(file.exists(file.path('data1_research/figures',paste0(D1R_FIGURES$id,'.png')))))
# Original coefficient/AUC results remain the current team values.
stopifnot(abs(W$models$est[4]-.05410640618026149)<1e-14,
 abs(W$auc$auc[3]-.7661752181500873)<1e-14)
testServer(data1_server,{
 session$setInputs(d1r_countries=c('us','gb'),d1r_dates=as.Date(c('2017-01-01','2018-12-31')),
  d1r_market=c('us','jp'),d1r_metric='mean_streams',d1r_initial='1',d1r_pair='1',d1r_map_day=89)
 stopifnot(nrow(calendar())==1460L,nrow(early())>0)
 for(id in c('d1r_p1_distribution','d1r_p1_relation','d1r_example_steps','d1r_calendar','d1r_market_plot','d1r_pop_days','d1r_pop_markets','d1r_longevity','d1r_recon','d1w_models','d1w_auc','d1r_map_spread','d1r_map_stay','d1r_pair_curve','d1r_result_models','d1r_result_quiet','d1r_result_auc')){
   z<-output[[id]];stopifnot(nchar(z)>100);cat('PASS render',id,'\n')
 }
 result<-jsonlite::fromJSON(output$d1r_result_models,simplifyVector=FALSE)
 stopifnot(all(abs(unlist(result$x$data[[1]]$x)-W$models$est)<1e-14))
 result<-jsonlite::fromJSON(output$d1r_result_quiet,simplifyVector=FALSE)
 stopifnot(all(abs(unlist(result$x$data[[1]]$x)-c(W$models$est[4],W$quiet_fit$est))<1e-14))
 result<-jsonlite::fromJSON(output$d1r_result_auc,simplifyVector=FALSE)
 added<-Filter(function(x)identical(x$name,'With first-week persistence'),result$x$data)
 stopifnot(length(added)==1,all(abs(unlist(added[[1]]$x)-W$auc$auc[c(3,5)])<1e-14))
 stopifnot(all(abs(W$gain$diff-(W$auc$auc[c(3,5)]-W$auc$auc[c(2,4)]))<1e-14))
 longevity<-jsonlite::fromJSON(output$d1r_longevity,simplifyVector=FALSE)
 stopifnot(identical(unlist(longevity$x$layout$xaxis$categoryarray),c('1–7 days','8–30 days','31–60 days','61–90 days')))
 widget<-jsonlite::fromJSON(output$d1r_calendar,simplifyVector=FALSE)
 stopifnot(identical(widget$x$layout$xaxis$type,'date'))
 session$setInputs(d1r_countries=character())
 stopifnot(nrow(calendar())==0L,grepl('Selected markets: 0',output$d1r_calendar_meta))
 e<-tryCatch({output$d1r_calendar;FALSE},error=function(e)inherits(e,'shiny.silent.error'));stopifnot(e)
 session$setInputs(d1r_metric='mean_share',d1r_initial='7')
 stopifnot(nchar(output$d1r_market_plot)>100,sum(early()$n)==34008L)
})
cat('PASS Data1 cohort, filters, old/new outputs, UI IDs, 90 figures and original RQ values\n')

stopifnot(all(vapply(c("id=\"d1_sound_map\"", "id=\"di_variance\"", "id=\"di_loading_family\"", "id=\"d1_ax_x\""), function(x) grepl(x,html,fixed=TRUE), logical(1))))
cat("PASS Restored audio PCA UI and controls\n")

# New composition must move original audio nodes intact, without duplicated output IDs.
parts<-d1r_legacy_parts()
stopifnot(length(parts$rq)==3L,length(parts$audio)==2L,
 position('id="d1_sound_map"')>position('data-value="audio"'),
 position('id="d1_sound_map"')<position('data-value="results"'),
 position('id="d1w_models"')>position('data-value="analysis"'),
 position('id="d1w_models"')<position('data-value="audio"'),
 W$events==382L,identical(W$recon$tracks,c(17928L,7108L,2988L,5984L)),all(W$recon$median_markets==1))
canonical<-function(x)gsub("[[:space:]]+","",x)
for(node in parts$audio)stopifnot(grepl(canonical(as.character(node)),canonical(html),fixed=TRUE))
testServer(data1_server,{
 session$setInputs(di_pc='PC1',d1_ax_x='PC1',d1_ax_y='PC2',d1_audio_single=FALSE,
  di_sample='전체 곡',di_outcome='진입곡의 추가 국가 수',di_stage='첫 주 반응 추가',di_cv_sample='전체 곡')
 for(id in c('di_variance','di_loading_family','d1_sound_map','di_global_forest','di_global_onset','di_expansion_forest','di_cv')){
  stopifnot(nchar(output[[id]])>100);cat('PASS preserved audio',id,'\n')
 }
 session$setInputs(di_pc='PC3',d1_ax_x='PC3',d1_audio_single=TRUE,di_sample='첫 주 1개국 차트 곡',di_cv_sample='첫 주 1개국 차트 곡')
 for(id in c('di_loading_family','d1_sound_map','di_expansion_forest','di_cv'))stopifnot(nchar(output[[id]])>100)
})
cat('PASS Four-tab storyline, exact original audio UI nodes, audio filters and event counts\n')

stopifnot(!grepl('data-value="overview"',html,fixed=TRUE),!grepl('id="d1r_p1_distribution"',html,fixed=TRUE),
 grepl('data-value="eda"',html,fixed=TRUE),grepl('Research Findings',html,fixed=TRUE))
# Read only the visible text in the translated EDA and results subtrees.
find_pane<-function(node,value){
 if(inherits(node,'shiny.tag')){
  if(identical(node$attribs[['data-value']],value))return(list(node))
  return(unlist(lapply(node$children,find_pane,value=value),recursive=FALSE))
 }
 if(is.list(node))return(unlist(lapply(node,find_pane,value=value),recursive=FALSE))
 list()
}
for(v in c('eda','results')){
 text<-as.character(find_pane(data1_ui(),v)[[1]])
 stopifnot(!grepl('[가-힣]',text,perl=TRUE),!grepl('·',text,fixed=TRUE))
}
stopifnot(identical(unname(d1r_country(c('US','gb','jp'))),c('United States','United Kingdom','Japan')))
testServer(data1_server,{
 session$setInputs(d1r_countries=c('us','gb'),d1r_dates=as.Date(c('2017-01-01','2018-12-31')),
  d1r_market=c('us','jp'),d1r_metric='mean_streams',d1r_initial='1',d1r_pair='1',d1r_map_day=89)
 for(id in c('d1r_calendar','d1r_market_plot','d1r_pop_days','d1r_pop_markets','d1r_longevity','d1r_recon','d1r_result_models','d1r_result_quiet','d1r_result_auc','d1r_calendar_meta','d1r_pop_meta','d1r_market_table','d1r_recon_table','d1r_definitions'))stopifnot(!grepl('[가-힣]',output[[id]],perl=TRUE))
 recon<-jsonlite::fromJSON(output$d1r_recon,simplifyVector=FALSE)
 stopifnot(all(unlist(recon$x$data[[1]]$y)==W$recon$mean_markets),all(unlist(recon$x$data[[2]]$y)==W$recon$median_markets))
 session$setInputs(d1r_map_day=0);stopifnot(nchar(output$d1r_map_spread)>100)
 session$setInputs(d1r_metric='mean_share',d1r_initial='7');stopifnot(!grepl('[가-힣]',output$d1r_market_plot,perl=TRUE),sum(early()$n)==34008L)
 session$setInputs(d1r_market=character());stopifnot(inherits(tryCatch(output$d1r_market_plot,error=identity),'shiny.silent.error'))
})
cat('PASS Overview removed; English EDA/Findings text, chart labels, tables, country names and unchanged numerical results\n')
# Main EDA is first-week only; optional day-one outputs keep their own window.
stopifnot(!grepl('id="d1r_initial"',html,fixed=TRUE),
 grepl('Optional background: day-one popularity',html,fixed=TRUE),
 grepl('Illustrative example, not an actual track',html,fixed=TRUE),
 grepl('Days in the first market',html,fixed=TRUE),sum(W$early$n)==W$n)
testServer(data1_server,{
 for(window in c(1L,7L)){
  x<-if(window==7L)early() else dayone()
  stopifnot(all(x$observation_days==window),sum(x$n)==34008L)
  msg<-if(window==7L)output$d1r_early_message$html else output$d1r_dayone_message$html
  stopifnot(grepl(sprintf('>%.1f<',x$mean_future_days[which.min(x$popularity_bin)]),msg,fixed=TRUE))
  for(k in c('days','markets')){
   result<-jsonlite::fromJSON(output[[paste0(if(window==7L)'d1r_pop_' else 'd1r_dayone_',k)]],simplifyVector=FALSE)
   expected<-x[[if(k=='days')'mean_future_days' else 'mean_future_markets']]
   stopifnot(all(abs(unlist(result$x$data[[1]]$y)-expected)<1e-12))
  }
 }
})
cat('PASS Fixed first-week main EDA, separate day-one context, stored values and RQ definitions\n')
# Expanded pair examples use real stored market-entry histories and explicit rules.
stopifnot(nrow(d1r_pairs)==8L,isTRUE(all.equal(d1r_pairs[1:2,],D1$pairs,check.attributes=FALSE)))
for(i in seq_len(nrow(d1r_pairs))){
 ids<-unlist(d1r_pairs[i,c('spread','stay')],use.names=FALSE)
 z<-D1$songs[match(ids,D1$songs$id),]
 stopifnot(all(z$markets1==1),length(unique(z$first_country))==1L)
 for(j in 1:2){e<-d1r_pair_entries[d1r_pair_entries$song_id==ids[j],];stopifnot(nrow(e)==z$new_after[j]+1L,all(e$lag_day>=0 & e$lag_day<=89),sum(e$lag_day==0)==1L)}
 if(i>2)stopifnot(abs(diff(z$first_rank))<=10,abs(diff(z$days_after))<=15,all(z$days_after>=60),z$new_after[1]>=10,z$new_after[2]==0)
}
testServer(data1_server,{
 for(i in seq_len(nrow(d1r_pairs))){session$setInputs(d1r_pair=as.character(i),d1r_map_day=89)
  for(id in c('d1r_pair_start','d1r_map_spread','d1r_map_stay','d1r_pair_curve'))stopifnot(nchar(output[[id]])>100)
 }
})
cat('PASS Eight pairs, original cases, source counts, matching rules and map outputs\n')

# No middle-dot separators in dynamic EDA/Findings plots, summaries or map tooltips.
testServer(data1_server,{
 session$setInputs(d1r_countries=c('us','gb'),d1r_dates=as.Date(c('2017-01-01','2018-12-31')),d1r_market=c('us','jp'),d1r_metric='mean_streams',d1r_initial='1',d1r_pair='3',d1r_map_day=89)
 for(id in c('d1r_calendar_meta','d1r_pop_meta','d1r_early_message','d1r_pop_days','d1r_pop_markets','d1r_result_auc','d1r_map_spread','d1r_map_stay','d1r_pair_curve'))stopifnot(!grepl('·',paste(unlist(output[[id]]),collapse=''),fixed=TRUE))
})
cat('PASS EDA and Findings contain no middle-dot separators\n')
# Three-step EDA keeps raw streams primary and normalisation contextual.
eda_pane<-html
for(label in c('Data Check','Starting Conditions','Research Design'))stopifnot(grepl(paste0('data-value="',label,'"'),eda_pane,fixed=TRUE))
for(label in c('Data Coverage','Market Differences','Early Popularity','Longevity &amp; Spread'))stopifnot(!grepl(paste0('data-value="',label,'"'),eda_pane,fixed=TRUE))
stopifnot(!grepl('id="d1r_metric"',eda_pane,fixed=TRUE),grepl('Context only: this normalised measure is not used',eda_pane,fixed=TRUE))
testServer(data1_server,{
 session$setInputs(d1r_market=c('us','jp'))
 x<-market();cc<-unique(x$country)[1];z<-x[x$country==cc,];z<-z[order(z$rank),]
 for(metric in c('mean_streams','mean_share')){
  widget<-jsonlite::fromJSON(output[[if(metric=='mean_streams')'d1r_market_plot' else 'd1r_market_share_plot']],simplifyVector=FALSE)
  stopifnot(all(abs(unlist(widget$x$data[[1]]$y)-z[[metric]])<1e-12))
 }
 session$setInputs(d1r_market=character())
 stopifnot(inherits(tryCatch(output$d1r_market_share_plot,error=identity),'shiny.silent.error'))
})
cat('PASS Three-step EDA, separate raw/share charts and unchanged stored values\n')
# Approved transition copy stays compact and does not overstate the subgroup result.
stopifnot(grepl('Does first-week chart persistence provide information about later country entry?',html,fixed=TRUE),
 grepl('Why new releases?',html,fixed=TRUE),grepl('First chart entry: −1 to +30 days from release',html,fixed=TRUE),
 grepl('Design &amp; sample reference',html,fixed=TRUE),
 !grepl('How much does the first week tell us about later spread?',html,fixed=TRUE),
 !grepl('songs that spread widely anyway',html,fixed=TRUE),
 grepl('Separate populations: a smaller association',html,fixed=TRUE))
cat('PASS Concise research question, cohort rationale, folded design reference and cautious RQ2 wording\n')
stopifnot(grepl('First-market chart days, days 1–7 → New-country entry, days 8–90',html,fixed=TRUE),
 grepl('Descriptive track sample',html,fixed=TRUE),!grepl('>EDA tracks<',html,fixed=TRUE))
cat('PASS Findings variable/window context and scoped descriptive-sample label\n')
