# English presentation for the user's EDA and Findings sections only.
# Keep the original Korean copy, RQ/audio UI and all analysis data intact.
D1R_EN<-jsonlite::fromJSON(file.path(dirname(.d1r_root),'data1_en.json'),simplifyVector=FALSE)
d1r_country<-function(x){
 keys<-tolower(as.character(x));labels<-unlist(D1R_EN$markets,use.names=TRUE)[keys]
 ifelse(is.na(labels),toupper(keys),unname(labels))
}
d1r_ko<-d1r_country # Retain the existing local helper API; do not replace global ko().
d1r_choices<-setNames(sort(unique(D1R$calendar$country)),d1r_country(sort(unique(D1R$calendar$country))))
d1r_eda_next<-function(x)div(class='d1r-next',strong('Next question · '),x)
d1r_eda_intro<-function(i)tagList(h3(D1R_EN$eda[[i]]$question),p(D1R_EN$eda[[i]]$why))
d1r_eda_end<-function(i)tagList(helpText(D1R_EN$eda[[i]]$finding),d1r_eda_next(D1R_EN$eda[[i]][['next']]))
d1r_timeline<-function()d1r_flow('Day-one information → Days 2–90 outcomes','First-week information → Days 8–90 outcomes')
d1r_coverage_demo<-function()d1r_flow('Chart observed + track present → Active day','Chart observed + track absent → Inactive day','Chart unobserved → Unknown (not zero)')
d1r_duration_demo<-function()tagList(
 p('Illustrative example · A track appears in one market on days 1, 2, 4 and 5.'),
 div(class='d1r-days',lapply(1:7,function(d)div(class=paste('d1r-day',if(d%in%c(1,2,4,5))'on' else 'off'),paste('Day',d),br(),if(d%in%c(1,2,4,5))'Present' else 'Absent'))),
 p('4 cumulative days · 2 consecutive days at most · Re-entry on day 4. A day active in any country is different from a day active in one specific market.'),
 d1r_flow('M1 · Countries entered on day 1','M90 · All countries entered by day 90','After day 1 · M90 − M1','Days 8–90 · M90 − M7'),
 helpText('M7 contains countries entered during the first seven days. Count new countries using set differences; exclude Global.'))
d1r_en_range<-function(labels,est,lo,hi,fmt,title,xtitle){
 plot_ly(y=factor(labels,levels=rev(labels)),x=est,type='scatter',mode='markers+text',marker=list(size=13,color=D1_SPREAD),
  error_x=list(type='data',symmetric=FALSE,array=hi-est,arrayminus=est-lo,color='#A9CDB8',thickness=3),
  text=sprintf(fmt,est),textposition='top center',cliponaxis=FALSE,
  hovertext=sprintf('%s<br>Estimate %+.3f<br>95%% CI %+.3f to %+.3f',labels,est,lo,hi),hoverinfo='text')%>%
  layout(title=title,margin=list(t=60,l=10),xaxis=list(title=xtitle,range=c(min(0,lo),max(hi))+c(-.12,.12)*(max(hi)-min(0,lo)),zeroline=FALSE),
   yaxis=list(title='',automargin=TRUE),shapes=list(list(type='line',x0=0,x1=0,yref='paper',y0=0,y1=1,line=list(dash='dot',color='#888'))))
}
d1r_audio_finding_ui<-function(){x<-audio$cv
 d1r_block('Finding 4 · Beyond Chart Behaviour',
 p(strong(sprintf('Audio-matched sample: %s tracks · 830 input features → %s PCs retaining 90%% of variance',fmt_int(nrow(audio$songs)),audio_k))),
 p('Tracks with and without later diffusion did not form clearly separated groups in the PCA space.'),
 p(strong('Onset rate · Approximately 41% higher Global streams')),
 p('A one-standard-deviation higher onset rate was associated with higher Global streaming performance. The positive association remained significant after multiple-testing adjustment (FDR q = 0.028).'),
 p(strong('Spectral brightness · Approximately 28% fewer additional countries')),
 p('After accounting for first-week chart behaviour, brighter tracks were associated with fewer additional countries among tracks that entered a new country.'),
 p(strong(sprintf('ROC-AUC · First-week behaviour %.3f → Representative audio features %.3f → Full audio PCA %.3f',x$roc_auc[2],x$roc_auc[3],x$roc_auc[4]))),
 p('Some individual audio features showed associations, but adding audio information did not improve new-country entry prediction in this matched sample.'),
 helpText('These are the existing audio results, translated without refitting. The audio-matched and new-release RQ samples differ; their performance scores are not directly comparable.'))
}
d1r_findings_end<-function()tagList(
 tags$details(tags$summary('Detailed findings summary'),
  p(sprintf('After adjustment, each extra first-week day was associated with %+.3f additional countries. In the separate sample without diffusion on days 2–7, the estimate was %+.3f.',W$models$est[4],W$quiet_fit$est)),
  p(sprintf('Adding persistence to day-one information increased ROC-AUC by %.4f. When early diffusion was already known, the increase was %.4f.',W$gain$diff[1],W$gain$diff[2])),
  helpText('The subgroup comparison does not identify a causal effect or a causal mediation percentage.')),
 d1r_audio_finding_ui(),tags$details(tags$summary('Research limitations'),tags$ul(lapply(D1R_EN$limits,tags$li))),
 d1r_block('From Data1 to Data2',d1r_flow('Data1 · What & Whether / Which tracks spread?','Data2 · Where & How / Which countries and connections?'),p(D1R_EN$transition)))
