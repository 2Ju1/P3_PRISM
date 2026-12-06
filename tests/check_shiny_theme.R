# Run the actual integrated app UI once; no analysis model refits added by the skin.
setwd('shiny')
code <- paste(readLines('app.R',encoding='UTF-8'),collapse='\n')
# Capture the existing UI immediately before the purely visual adapter.
code <- sub('ui <- prism_style_ui(ui)','prism_test_original_ui <- ui; ui <- prism_style_ui(ui)',code,fixed=TRUE)
env <- new.env(parent=globalenv())
invisible(eval(parse(text=code),envir=env))
original <- htmltools::renderTags(env$prism_test_original_ui)$html
rendered <- htmltools::renderTags(env$ui)
styled <- rendered$html
ids <- function(x)regmatches(x,gregexpr(' id="[^"]+"',x))[[1]]
stopifnot(identical(ids(original),ids(styled)),!anyDuplicated(ids(styled)))
controls <- function(node){
 if(inherits(node,'shiny.tag')){
  if(node$name %in% c('input','select','textarea','button'))return(as.character(node))
  return(unlist(lapply(node$children,controls),use.names=FALSE))
 }
 if(is.list(node))return(unlist(lapply(node,controls),use.names=FALSE))
 character()
}
stopifnot(identical(controls(env$prism_test_original_ui),controls(env$ui)))
for(value in c('PCA','Data 2 · Migration &amp; Language','AI'))stopifnot(grepl(paste0('data-value="',value,'"'),styled,fixed=TRUE))
stopifnot(grepl('prism-page prism-pca',styled,fixed=TRUE),grepl('prism-page prism-data2',styled,fixed=TRUE),grepl('prism-page prism-ai',styled,fixed=TRUE),grepl('prism-theme.css?v=1',rendered$head,fixed=TRUE))
# Data1 is the reference and is passed through with its original UI node untouched.
walk<-function(n){
 if(inherits(n,'shiny.tag')){
  if(identical(n$attribs[['data-value']],'Data 1 · Stay or Spread'))return(list(n))
  return(unlist(lapply(n$children,walk),recursive=FALSE))
 }
 if(is.list(n))return(unlist(lapply(n,walk),recursive=FALSE))
 list()
}
stopifnot(identical(as.character(walk(env$prism_test_original_ui)[[1]]),as.character(walk(env$ui)[[1]])))
cat('PASS All integrated UI IDs, controls/options/defaults and Data1 subtree unchanged; PCA/Data2/AI presentation adapted\n')
