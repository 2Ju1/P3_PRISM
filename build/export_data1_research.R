# Export existing results only; never refit checkpoints or prediction models.
# Rscript build/export_data1_research.R /path/to/Jiwon_semi_final
args <- commandArgs(TRUE)
stopifnot(length(args)==1L)
src <- normalizePath(args[1]); repo <- normalizePath('.')
catalog <- as.data.frame(readRDS(file.path(src,'data/core/data_catalog.rds')))
read_core <- function(k) {
  f<-catalog$file[match(k,catalog$key)]
  p<-file.path(src,'data',f);if(!file.exists(p))p<-file.path(src,'data/core',f)
  stopifnot(file.exists(p));as.data.frame(readRDS(p))
}
songs<-as.data.frame(readRDS(file.path(src,'data/songs.rds')))
stopifnot(nrow(songs)==34008L)
tables<-list(calendar=read_core('cp1__market_calendar'),markets=read_core('cp2__market_summary'),
  rank_streams=read_core('cp2__market_rank_streams'),early_bins=read_core('cp2__early_future_bins'),
  definitions=read_core('cp2__duration_definitions'),horizons=read_core('cp2__horizon_same90_cohort_distribution'),
  quality=read_core('cp1__date_quality'),normalization=read_core('cp2__normalization_check'))
for(n in c('calendar','markets','rank_streams','normalization'))tables[[n]]<-tables[[n]][as.character(tables[[n]]$country)!='global',,drop=FALSE]
# Descriptive summaries of the existing, identical 90-day cohort.
history<-read_core('cp2__artist_prior_relationship')
active90<-history$fixed90_active_days[match(songs$song_id,history$song_id)]
b<-cut(active90,c(0,7,30,60,90),labels=c('1–7일','8–30일','31–60일','61–90일'))
tables$longevity<-data.frame(group=levels(b),n=as.integer(table(b)),
 mean_total_markets=as.numeric(tapply(songs$markets1+songs$early_new+songs$new8_90,b,mean)),
 mean_new8_90=as.numeric(tapply(songs$new8_90,b,mean)))
# Active days here must be the fixed 90-day value; validate against supported range.
stopifnot(all(!is.na(active90) & active90>=1 & active90<=90),sum(tables$longevity$n)==34008L)
tables$initial_markets<-as.data.frame(table(songs$markets1));names(tables$initial_markets)<-c('markets','n')
tables$initial_markets$markets<-as.integer(as.character(tables$initial_markets$markets))
plots<-as.data.frame(readRDS(file.path(src,'data/core/plot_catalog.rds')))
w<-readRDS('shiny/data1/data1_firstweek.rds')
# Shared JSON makes the Shiny and Python displays use exactly the same W results.
jsonlite::write_json(w,'/private/tmp/p3-firstweek.json',auto_unbox=TRUE,dataframe='rows',digits=15,na='null')
for(app in c('shiny','streamlit')){
 out<-file.path(repo,app,'data1_research');dir.create(out,recursive=TRUE,showWarnings=FALSE)
 for(n in names(tables)){
  con<-gzfile(file.path(out,paste0(n,'.csv.gz')),'wt',encoding='UTF-8')
  write.csv(tables[[n]],con,row.names=FALSE,na='');close(con)
 }
 # Only catalogue fields needed by the app; no speaker notes.
 write.csv(plots[,c('id','section','title','unit','question','note')],file.path(out,'figures.csv'),row.names=FALSE,fileEncoding='UTF-8')
 dir.create(file.path(out,'figures'),showWarnings=FALSE)
 stopifnot(all(file.copy(file.path(src,'www/eda',paste0(plots$id,'.png')),file.path(out,'figures'),overwrite=TRUE)))
 file.copy('/private/tmp/p3-firstweek.json',file.path(out,'firstweek.json'),overwrite=TRUE)
 jsonlite::write_json(list(source='Jiwon_semi_final existing result snapshot',records=7170112L,tracks=42289L,eda_n=nrow(songs),
  adjusted_n=33938L,firstweek_n=w$n,firstweek_adjusted_n=w$n_same,firstweek_quiet_n=w$n_quiet,
  firstweek_period=as.character(w$period),markets=59L,figures=nrow(plots),refit=FALSE),file.path(out,'metadata.json'),auto_unbox=TRUE,pretty=TRUE)
}
cat('Exported identical Data1 research tables and 90 figures for both apps. No model fitting.\n')
