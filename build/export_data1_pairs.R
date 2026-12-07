# Run from repository root: Rscript build/export_data1_pairs.R /path/to/first_markets.rds
# Reuses stored results; no models are fitted. Existing original assets are not overwritten.
args<-commandArgs(trailingOnly=TRUE);stopifnot(length(args)==1L)
x<-readRDS('shiny/data1/data1_story.rds');s<-x$songs;f<-readRDS(args[1]);f$country<-toupper(as.character(f$country));f<-f[f$lag_day<=89 & f$country!='GLOBAL',]
# Verify source identity against existing packaged chart-entry records.
a<-x$entries[order(x$entries$song_id,x$entries$country),c('song_id','country','lag_day')];b<-f[f$song_id%in%unique(a$song_id),c('song_id','country','lag_day')];b<-b[order(b$song_id,b$country),];rownames(a)<-rownames(b)<-NULL;stopifnot(identical(a,b))
z<-s[s$markets1==1 & !is.na(s$first_country) & s$days_after>=60,];high<-z[z$new_after>=10,];low<-z[z$new_after==0,];pairs<-data.frame()
for(i in seq_len(nrow(high))){h<-high[i,];l<-low[low$first_country==h$first_country & abs(low$first_rank-h$first_rank)<=10 & abs(low$days_after-h$days_after)<=15,];if(nrow(l)){l<-l[order(abs(l$first_rank-h$first_rank),abs(l$days_after-h$days_after),l$id),][1,];pairs<-rbind(pairs,data.frame(spread=h$id,stay=l$id,rank_gap=abs(l$first_rank-h$first_rank),days_gap=abs(l$days_after-h$days_after),extra=h$new_after))}}
pairs<-pairs[order(-pairs$extra,pairs$rank_gap,pairs$spread),];
p<-pairs;used<-c(x$pairs$spread,x$pairs$stay);countries<-character();keep<-integer()
for(i in seq_len(nrow(p))){country<-s$first_country[match(p$spread[i],s$id)];if(country%in%countries || any(c(p$spread[i],p$stay[i])%in%used))next;keep<-c(keep,i);countries<-c(countries,country);used<-c(used,p$spread[i],p$stay[i]);if(length(keep)==6)break}
p<-p[keep,];label<-function(id)paste0(s$title[match(id,s$id)],' (',s$artist[match(id,s$id)],')');new<-data.frame(label=paste(label(p$spread),'vs',label(p$stay)),spread=p$spread,stay=p$stay)
pairs<-rbind(x$pairs,new);f<-readRDS(args[1]);entries<-f[f$song_id%in%c(pairs$spread,pairs$stay) & f$lag_day<=89,c('song_id','country','lag_day')];entries$country<-toupper(as.character(entries$country));entries<-entries[entries$country!='GLOBAL',]
dir.create('shiny/data1_pair_explorer',showWarnings=FALSE);write.csv(pairs,'shiny/data1_pair_explorer/pairs.csv',row.names=FALSE);con<-gzfile('shiny/data1_pair_explorer/entries.csv.gz','wt');write.csv(entries,con,row.names=FALSE);close(con);print(pairs)
