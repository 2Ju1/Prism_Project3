# Narrative and composition only. Original RQ/audio UI nodes and servers are reused.
D1R_J<-jsonlite::fromJSON(file.path(.d1r_root,'journey.json'),simplifyVector=FALSE)
d1r_flow<-function(...){div(class='d1r-flow',lapply(list(...),function(x)div(class='d1r-step',x)))}
d1r_next<-function(x,label='다음 질문 · ')div(class='d1r-next',strong(label),x)
d1r_eda_intro<-function(i)tagList(h3(D1R_J$eda[[i]]$question),p(D1R_J$eda[[i]]$why))
d1r_eda_end<-function(i)tagList(helpText(D1R_J$eda[[i]]$finding),d1r_next(D1R_J$eda[[i]][["next"]]))
d1r_timeline<-function()d1r_flow('첫날 정보 → 2–90일 성과','첫 7일 정보 → 8–90일 성과')
d1r_coverage_demo<-function()d1r_flow('차트 관측 + 곡 있음 → 등장일','차트 관측 + 곡 없음 → 미등장','차트 미관측 → 판단 불가 (0 아님)')
d1r_duration_demo<-function()tagList(
 p('설명용 가상 사례 · 한 시장에서 1·2·4·5일에 등장한 곡'),
 div(class='d1r-days',lapply(1:7,function(d)div(class=paste('d1r-day',if(d%in%c(1,2,4,5))'on' else 'off'),paste0(d,'일'),br(),if(d%in%c(1,2,4,5))'등장' else '미등장'))),
 p('누적 4일 · 최장 연속 2일 · 4일째 재진입. 전체 국가 중 한 곳이라도 등장한 날과 특정 시장 등장일은 서로 다릅니다.'),
 d1r_flow('첫날 국가 집합 M1','90일 총 국가 집합 M90','첫날 이후 신규: M90 − M1','8–90일 신규: M90 − M7'),
 helpText('M7은 첫 7일에 진입한 국가의 집합입니다. 신규 국가는 집합 차이로 세며 Global은 제외합니다.'))
d1r_legacy_parts<-function(){
 u<-data1_existing_ui();blocks<-Filter(function(z)inherits(z,'shiny.tag')&&identical(z$name,'div')&&grepl('d1-block',paste(z$attribs$class)),u$children)
 title<-function(z)paste(unlist(z$children[[1]]$children),collapse='')
 labels<-vapply(blocks,title,character(1))
 list(rq=blocks[grepl('^RQ [123] ',labels)],audio=blocks[grepl('^[12]\\. ',labels)],methods=blocks[labels=='분석 대상'],summary=blocks[grepl('^정리:',labels)])
}
d1r_audio_ui<-function(){z<-d1r_legacy_parts();tagList(
 h2('Beyond Popularity: Does the Music Itself Matter?'),p('Do audio features provide information about international diffusion beyond chart behaviour?'),
 div(class='d1-page d1-audio-page',tags$style(HTML(D1_CSS)),z$audio,z$methods))}
d1r_design_ui<-function()tagList(
 div(class='d1r-rq-context',strong('First-market days 1–7 → New-country entry on days 8–90'),
  span(sprintf('%s tracks in adjusted / prediction comparisons',fmt_int(W$n_same)))),
 tags$details(class='d1r-eda-detail d1r-rq-reminder',tags$summary('Design & sample reference'),
  d1r_facts('Input'='Days appearing in the first market during days 1–7','Outcomes'='Count of, or any, additional country entries on days 8–90',
   'New releases'=fmt_int(W$n),'Adjusted / prediction sample'=fmt_int(W$n_same),
   'No first-week diffusion: adjusted sample'=fmt_int(W$n_quiet),
   'Prediction positives'=sprintf('%s (%.2f%%)',fmt_int(W$events),100*W$events/W$n_auc))))
D1R_RQ_NEXT<-list('But could this relationship be related to spread that had already started in the first week?','Even if we know day-one conditions and first-week spread, do first-week chart days add predictive information?','Beyond chart behaviour, does the music itself provide information about spread?')
d1r_rq_ui<-function(){z<-d1r_legacy_parts();stopifnot(length(z$rq)==3,length(z$audio)==2)
 tagList(d1r_design_ui(),div(class='d1-page',tags$style(HTML(D1_CSS)),tabsetPanel(id='d1r_rq',
  tabPanel('RQ1 · Association',value='rq1',z$rq[[1]],
   p(sprintf('Share entering a new country later: 1–3 days in week 1 %.2f%% / 4–7 days %.2f%%',100*W$groups$any_new[1],100*W$groups$any_new[2])),
   d1r_next(D1R_RQ_NEXT[[1]],'Next question · ')),
  tabPanel('RQ2 · Early spread',value='rq2',z$rq[[2]],d1r_next(D1R_RQ_NEXT[[2]],'Next question · ')),
  tabPanel('RQ3 · Predictive information',value='rq3',z$rq[[3]],
   d1_block('Overall: staying longer on the chart is not enough to explain spread',
    p('Saying that a song reaches other countries just because it stayed longer on the chart is an overreach.'),
    tags$ul(
     tags$li(sprintf('The separate subgroup without first-week diffusion has a smaller estimated association (%+.3f versus %+.3f countries per extra day).',W$models$est[4],W$quiet_fit$est)),
     tags$li(sprintf('First-week chart days alone barely rank the songs that spread (score %.3f), while day-one conditions do much better (%.3f).',W$auc$auc[1],W$auc$auc[2])),
     tags$li('The subgroup comparison does not identify a causal effect. Adding persistence provides a modest cross-validated prediction gain.'))),
   d1r_next(D1R_RQ_NEXT[[3]],'Next question · ')))))
}
d1r_journey_ui<-function(){j<-D1R_J;p1<-j$p1;m<-D1R_META
 tagList(h2(j$main_question),p(j$main_ko),d1r_flow('Project 1 · Discovery','Project 2 · Exploration','Project 3 · Data Understanding','RQ → 관련성 → 예측','음향 특성 확장 → 연구 결과'),
 d1r_block('Research Background · 성공과 국가 간 확산',p('How is musical success made on Spotify?'),p('How does music spread across borders?'),p('두 질문을 연결하는 차트 지속성과 국가 간 확산의 관계에서 출발했습니다.')),
 d1r_block('Project 1 · What We Found',helpText('2023–2024 · 최초 진입 후 90일 · Project 1 PDF 21–23쪽 · 원문 대조 완료'),
 fluidRow(column(3,div(class='d1r-stat',strong('분석 곡'),div(class='d1r-value',fmt_int(p1$n)))),column(3,div(class='d1r-stat',strong('활동일 중앙값'),div(class='d1r-value','8일'))),column(3,div(class='d1r-stat',strong('국가 수 중앙값'),div(class='d1r-value','1개국'))),column(3,div(class='d1r-stat',strong('Spearman ρ'),div(class='d1r-value','0.25')))),
 fluidRow(column(6,plotlyOutput('d1r_p1_distribution',height='340px')),column(6,plotlyOutput('d1r_p1_relation',height='340px'))),
 p('대부분은 오래 남거나 여러 국가에 진입하지 못했지만, 활동 기간이 길수록 많은 국가에 진입하는 경향을 관측했습니다.'),tags$details(tags$summary('자료 출처와 확인 범위'),p(p1$source))),
 d1r_block('Project 2 · What Was Missing',p('Project 2에서는 국가별 최초 진입과 다음 진입 경로를 탐색했습니다. 이제 초기 차트 반응이 이후 확산을 얼마나 설명하고 예측하는지 묻습니다.'),tags$details(tags$summary('Project 2 공개 화면 확인 범위'),p(j$project2_source_note)),
 tableOutput('d1r_example_table'),plotlyOutput('d1r_example_steps',height='320px'),
 helpText('설명용 가상 사례입니다. 두 곡 모두 90일 활동·총 5개국이지만, A는 첫날 5개국, B는 1개국에서 순차 진입합니다.'),
 p('같은 90일의 활동일과 국가 수만 비교하면 어느 현상이 먼저였는지 알기 어렵습니다.'),
 tags$details(tags$summary('요약에서 일별 기록으로 돌아간 이유'),p('시장별 관측 범위, 순위·재생 수의 변화, 누적·연속 활동일, 최초 동시 진입·이후 추가 진입과 국가별 진입 시점은 일별 기록에서 확인해야 합니다.'))),
 d1r_block('Project 3 · Our New Approach',h3(j$question),p(j$question_ko),d1r_flow('일별 기록 확인','초기 1–7일 / 이후 8–90일 분리','관련성 분석','추가 예측 정보 검증'),p(j$period_note)),
 d1r_block('Data Structure & Cohort · 서로 다른 분석 집단',
 p('원자료 한 행 = 곡 × 시장 × 날짜. 같은 곡이 여러 날짜·시장에 등장하므로 기록 수와 곡 수가 다릅니다.'),tableOutput('d1r_row_example'),helpText('위 표는 행의 의미를 설명하는 가상 예시이며 실제 관측값이 아닙니다.'),
 d1r_flow(sprintf('2017–2018 일별 기록 %s행',fmt_int(m$records)),sprintf('국가 차트 %s곡 · %s시장',fmt_int(m$tracks),m$markets)),
 fluidRow(column(6,div(class='d1r-cohort',strong('전체 곡 EDA · 별도 정의'),p(sprintf('동일 90일 관측 %s곡',fmt_int(m$eda_n))))),column(6,div(class='d1r-cohort',strong('신곡 RQ · 별도 정의'),p(sprintf('%s곡 → 공통 조정·예측 %s곡',fmt_int(W$n),fmt_int(W$n_same))),p(sprintf('첫 주 확산 없는 조정 %s곡',fmt_int(W$n_quiet)))))),
 helpText('두 분기는 서로 다른 조건으로 정의한 분석 집단입니다. 위에서 아래로 모두 순차 필터링된 흐름이 아닙니다. Global은 국가 수에서 제외합니다.')))
}
d1r_audio_finding_ui<-function(){x<-audio$cv
 d1r_block('Finding 4 · Beyond Chart Behavior',
 p(strong(sprintf('음향 매칭 %s곡 · PCA 입력 변수 830개 → 주성분 108개(분산 90%% 보존)',fmt_int(nrow(audio$songs))))),
 p('PCA 공간에서 확산곡과 미확산곡은 뚜렷하게 구분되지 않았습니다.'),
 p(strong('소리 시작 빈도 · Global 스트리밍 약 41% 증가')),
 p('소리 시작 빈도가 1표준편차 높을 때 글로벌 스트리밍 성과가 높았으며, 다중검정 보정 이후에도 유의미한 양의 관계를 보였습니다(FDR q=0.028).'),
 p(strong('소리의 밝기 · 추가 진입 국가 수 약 28% 감소')),
 p('첫 주 차트 반응을 보정한 결과, 새로운 국가에 진입한 곡 중 소리의 밝기가 높을수록 추가 진입 국가 수가 적었습니다.'),
 p(strong(sprintf('예측 성능(ROC-AUC) · 첫 주 반응 %.3f → 대표 음향 추가 %.3f → 전체 음향 PCA 추가 %.3f',x$roc_auc[2],x$roc_auc[3],x$roc_auc[4]))),
 p('일부 음향 특성에서 유의미한 관계가 나타났지만, 음향 정보를 추가하더라도 새로운 국가 진입에 대한 예측 성능은 개선되지 않았습니다.'),
 p('음악을 구성하는 핵심 요소가 반드시 음악의 인기와 국가 간 확산을 설명하는 핵심 요소는 아니었습니다.'))
}
d1r_findings_end<-function()tagList(
 tags$details(tags$summary('분석 요약 자세히 보기'),d1r_legacy_parts()$summary,helpText('위 수치는 서로 다른 집단의 조건부 관련성을 비교한 것입니다. 원인이나 인과적 매개 비율로 해석하지 않습니다.')),
 d1r_audio_finding_ui(),tags$details(tags$summary('연구 한계'),tags$ul(lapply(D1R_J$limits,tags$li))),
 d1r_block('From Data1 to Data2',d1r_flow('Data1 · What & Whether / 어떤 곡이 확산되는가?','Data2 · Where & How / 어디에 어떤 국가 간 패턴이 나타나는가?'),p(D1R_J$transition)))
d1r_journey_server<-function(input,output,session){
 output$d1r_p1_distribution<-renderPlotly({z<-D1R_J$p1;d1r_bar(c('활동 ≤7일','90일 모두 활동','한 국가만','10개국 이상'),c(z$short_pct,z$full_pct,z$single_pct,z$ten_pct),'Project 1 · 분포 요약 (47,044곡)','곡 비율 (%)')})
 output$d1r_p1_relation<-renderPlotly({z<-D1R_J$p1;d1r_bar(c('활동 1–7일','활동 90일'),c(z$short_ten_pct,z$full_ten_pct),'Project 1 · 10개국 이상 진입','각 활동 집단 내 비율 (%)')})
 output$d1r_example_table<-renderTable(data.frame(가상곡=c('A','B'),활동일=c(90,90),총진입국가=c(5,5),첫날진입국가=c(5,1)))
 output$d1r_example_steps<-renderPlotly({d1r_layout(plot_ly(x=c(1,20,40,60,90),y=rep(5,5),name='가상 A · 첫날 동시',type='scatter',mode='lines+markers',line=list(shape='hv',color='#14633F'))%>%add_trace(y=1:5,name='가상 B · 순차 진입',line=list(shape='hv',color='#E3A21A')),'설명용 가상 사례 · 같은 요약, 다른 과정','누적 진입 국가 수')%>%layout(xaxis=list(title='최초 진입 후 일수',range=c(1,90)),yaxis=list(range=c(0,6),dtick=1))})
 output$d1r_row_example<-renderTable(data.frame(가상곡=c('A','A','A'),시장=c('미국','영국','미국'),날짜=c('Day 1','Day 1','Day 2'),설명=c('같은 곡·다른 시장','같은 곡·다른 시장','같은 곡·다른 날짜')))
 output$d1r_recon_table<-renderTable(data.frame(활동기간=W$recon$duration_group,곡수=W$recon$tracks,평균국가수=round(W$recon$mean_markets,2),중앙값=W$recon$median_markets))
 output$d1r_gain_table<-renderTable(data.frame(비교=W$gain$compare,AUC증가=W$gain$diff,하한=W$gain$lo,상한=W$gain$hi),digits=4)
}
