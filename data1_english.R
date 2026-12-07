# English presentation for the user's EDA and Findings sections only.
# Keep the original Korean copy, RQ/audio UI and all analysis data intact.
D1R_EN<-jsonlite::fromJSON(file.path(dirname(.d1r_root),'data1_en.json'),simplifyVector=FALSE)
d1r_country<-function(x){
 keys<-tolower(as.character(x));labels<-unlist(D1R_EN$markets,use.names=TRUE)[keys]
 ifelse(is.na(labels),toupper(keys),unname(labels))
}
d1r_ko<-d1r_country # Retain the existing local helper API; do not replace global ko().
d1r_choices<-setNames(sort(unique(D1R$calendar$country)),d1r_country(sort(unique(D1R$calendar$country))))
d1r_eda_next<-function(x)div(class='d1r-next',strong('Next question: '),x)
d1r_eda_intro<-function(i)tagList(h3(D1R_EN$eda[[i]]$question),p(D1R_EN$eda[[i]]$why))
d1r_eda_end<-function(i)tagList(helpText(D1R_EN$eda[[i]]$finding),d1r_eda_next(D1R_EN$eda[[i]][['next']]))
d1r_timeline<-function()d1r_flow('Day-one information → Days 2–90 outcomes','First-week information → Days 8–90 outcomes')
d1r_coverage_demo<-function()d1r_flow('Chart observed + track present → Active day','Chart observed + track absent → Inactive day','Chart unobserved → Unknown (not zero)')
d1r_duration_demo<-function()tagList(
 h4('Illustrative example: One track in one market'),
 div(class='d1r-days',lapply(1:7,function(d)div(class=paste('d1r-day',if(d%in%c(1,2,4,5))'on' else 'off'),paste('Day',d),br(),if(d%in%c(1,2,4,5))'Present' else 'Absent'))),
 d1r_facts('Cumulative days'='4: Days 1, 2, 4 and 5','Longest spell'='2 consecutive days','Re-entry'='Day 4','Counting unit'='Active in any country ≠ active in one specific market'),
 d1r_flow('M1: Countries entered on day 1','M90: All countries entered by day 90','After day 1: M90 − M1','Days 8–90: M90 − M7'),
 tags$ul(class='d1r-method-list',tags$li('M7 = markets entered during the first seven days.'),tags$li('New markets = set difference: Global excluded.')))
d1r_en_range<-function(labels,est,lo,hi,fmt,title,xtitle){
 plot_ly(y=factor(labels,levels=rev(labels)),x=est,type='scatter',mode='markers+text',marker=list(size=13,color=D1_SPREAD),
  error_x=list(type='data',symmetric=FALSE,array=hi-est,arrayminus=est-lo,color='#A9CDB8',thickness=3),
  text=sprintf(fmt,est),textposition='top center',cliponaxis=FALSE,
  hovertext=sprintf('%s<br>Estimate %+.3f<br>95%% CI %+.3f to %+.3f',labels,est,lo,hi),hoverinfo='text')%>%
  layout(title=title,margin=list(t=60,l=10),xaxis=list(title=xtitle,range=c(min(0,lo),max(hi))+c(-.12,.12)*(max(hi)-min(0,lo)),zeroline=FALSE),
   yaxis=list(title='',automargin=TRUE),shapes=list(list(type='line',x0=0,x1=0,yref='paper',y0=0,y1=1,line=list(dash='dot',color='#888'))))
}
d1r_audio_finding_ui<-function(){x<-audio$cv
 d1r_block('Finding 4: Beyond Chart Behaviour',
 p(strong(sprintf('Audio-matched sample: %s tracks: 830 input features → %s PCs retaining 90%% of variance',fmt_int(nrow(audio$songs)),audio_k))),
 p('Tracks with and without later diffusion did not form clearly separated groups in the PCA space.'),
 p(strong('Onset rate: Approximately 41% higher Global streams')),
 p('A one-standard-deviation higher onset rate was associated with higher Global streaming performance. The positive association remained significant after multiple-testing adjustment (FDR q = 0.028).'),
 p(strong('Spectral brightness: Approximately 28% fewer additional countries')),
 p('After accounting for first-week chart behaviour, brighter tracks were associated with fewer additional countries among tracks that entered a new country.'),
 p(strong(sprintf('ROC-AUC: First-week behaviour %.3f → Representative audio features %.3f → Full audio PCA %.3f',x$roc_auc[2],x$roc_auc[3],x$roc_auc[4]))),
 p('Some individual audio features showed associations, but adding audio information did not improve new-country entry prediction in this matched sample.'),
 p(style='color: #166345;', 'The audio-matched sample differs from the earlier new-release sample. Therefore, we focus on changes in predictive performance after adding audio features rather than directly comparing scores across the two analyses.'))
}
# Interpretation boundaries: diagrams describe the study design, not new results.
d1r_limit_card<-function(number,title,...){div(class='d1r-limit-card',div(class='d1r-limit-heading',span(class='d1r-limit-number',number),h4(title)),...)}
d1r_limitations_ui<-function(){
 tags$details(class='d1r-eda-detail d1r-limitations',tags$summary('Research limitations'),
  div(class='d1r-limit-intro',strong('What these results can support'),span('Four boundaries for interpreting the findings')),
  div(class='d1r-limit-grid',
   d1r_limit_card('1.','Chart entry is our observation',
    div(class='d1r-boundary',div(span('OBSERVED'),strong('National chart records')),div(span('OUTSIDE THE DATA'),strong('All releases and all listening'))),
    tags$ul(tags$li('First observed entry may not be the true debut.'),tags$li('Missing chart days are unknown, not zero.'),tags$li('Market entry does not identify listener movement or artist nationality.'))),
   d1r_limit_card('2.','Different samples answer different questions',
    div(class='d1r-sample-strip',
     div(strong(fmt_int(D1R_META$eda_n)),span('Descriptive track sample')),
     div(strong(fmt_int(W$n)),span('New-release RQ tracks')),
     div(strong(fmt_int(nrow(audio$songs))),span('Audio-matched tracks'))),
    div(class='d1r-limit-note',sprintf('Adjusted / prediction sample: %s tracks',fmt_int(W$n_same))),
    div(class='d1r-limit-emphasis','Scores across these samples are not directly comparable.')),
   d1r_limit_card('3.','Association does not establish a cause',
    div(class='d1r-association',span('First-week persistence'),strong('↔'),span('Later country entry')),
    div(class='d1r-limit-emphasis','Observed association ≠ causal effect'),
    tags$ul(tags$li('Adjustment accounts for measured starting conditions.'),tags$li('Unmeasured differences can still affect the relationship.'),tags$li('The subgroup reduction is not a causal mediation percentage.'))),
   d1r_limit_card('4.','Cross-validation is not a future test',
    div(class='d1r-fold-label','Artist-grouped 5-fold cross-validation'),
    div(class='d1r-folds',lapply(1:5,function(i)span(paste('Fold',i)))),
    div(class='d1r-future-boundary',strong('Later releases'),span('External time-based test not performed')),
    div(class='d1r-limit-emphasis','AUC measures ranking ability, not percentage correct.'))),
  div(class='d1r-limit-footer','Interpret within the observed periods, follow-up windows and cohort definitions.'))
}
d1r_findings_end<-function()tagList(
 d1r_audio_finding_ui(),
 div(class='d1r-card d1r-research-bridge',
  h3('Research limitations & the next question'),
  d1r_limitations_ui(),
  div(class='d1r-bridge-heading',span('FROM TRACKS TO COUNTRY RELATIONSHIPS'),h4('Which tracks spread — and where do they go?')),
  div(class='d1r-bridge-grid',
   div(class='d1r-bridge-node',span(class='d1r-bridge-kicker','DATA1'),h4('Which tracks spread?'),
    div(class='d1r-bridge-unit','Unit: individual tracks'),
    div(style='border-top:1px solid #D8E5DC;margin-top:18px;padding-top:12px;',
     strong(style='color:#14633F;','Chart Behaviour'),
     tags$ul(tags$li('Early popularity'),tags$li('First-week persistence'),tags$li('Later country entry'))),
    div(style='border-top:1px solid #D8E5DC;margin-top:18px;padding-top:12px;',
     strong(style='color:#14633F;','Audio Features'),
     tags$ul(tags$li('Audio patterns (PCA)'),tags$li('Popularity and diffusion'),tags$li('Predictive performance')))),
   div(class='d1r-bridge-gap',span(class='d1r-bridge-kicker','THE NEXT QUESTION'),
    strong('Where does diffusion go?'),span(class='d1r-bridge-arrow','→'),span('Beyond chart behaviour and audio features, how are country connections related to music diffusion?')),
   div(class='d1r-bridge-node d1r-bridge-destination',span(class='d1r-bridge-kicker','DATA2'),h4('How are countries connected?'),
    div(class='d1r-bridge-unit','Unit: relationships between countries'),
    tags$ul(tags$li('Country-to-country flows'),tags$li('Human migration'),tags$li('Shared language'))))))
