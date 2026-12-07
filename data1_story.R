# ---- Data 1: 첫 주에 오래 머문 곡은 더 멀리 퍼질까? (RQ 1–3) -----------------------
# app.R이 Data 2 준비(ko(), LANG_COLORS, iso3_of, GEO_LAYOUT, L, add_geo_route, bridge)를 마친 뒤 source()한다.
# 앱은 모형을 새로 적합하지 않는다. 지금까지 분석한 결과만 data1/의 rds 두 개에서 읽는다.
# (만드는 코드: build/build_team_data1.R, build/build_data1_firstweek.R)
# 화면 문구는 통계 용어 없이 쓴다. 전문 수치는 맨 아래 "통계를 아는 사람용" 접기에만 둔다.

d1_path <- "data1/data1_story.rds"
d1w_path <- "data1/data1_firstweek.rds"   # 첫 주 분석 (만드는 코드: build/build_data1_firstweek.R)
d1_ready <- file.exists(d1_path) && file.exists(d1w_path)
if (d1_ready) { D1 <- readRDS(d1_path); W <- readRDS(d1w_path) }
source("data1_audio_module.R", local = FALSE)

# 색: 진한 초록 = 멀리 퍼진 곡, 황색 = 오래 남은 날·소리, 옅은 초록 = 비교 기준.
D1_SPREAD <- "#14633F"
D1_STAY <- "#E3A21A"
D1_GRAY <- "#A9CDB8"
D1_SOUND <- "#E3A21A"
d1_pct <- function(x) sprintf("%.0f%%", 100 * x)
d1_muted <- function(...) p(class = "text-muted", ...)

if (d1_ready) {
  d1_songs <- D1$songs
  d1_n <- nrow(d1_songs)
  d1_bridge_choices <- setNames(D1$bridge_ids, sprintf("%s · %s (%s에서 시작)",
    d1_songs$title[match(D1$bridge_ids, d1_songs$id)], d1_songs$artist[match(D1$bridge_ids, d1_songs$id)],
    ko(d1_songs$first_country[match(D1$bridge_ids, d1_songs$id)])))
  d1_pc_choices <- setNames(paste0("PC", 1:5), paste0("PC", 1:5))
}


# ROC-AUC 점수 막대. 0.5는 무작위 순위와 같은 기준이다.
d1_score_bars <- function(labels, scores, colors, title) {
  f <- factor(labels, levels = rev(labels))
  plot_ly(y = f, x = 100 * scores - 50, base = 50, type = "bar", orientation = "h", marker = list(color = colors),
          text = sprintf("%.3f", scores), textposition = "outside", cliponaxis = FALSE,
          hovertext = sprintf("%s<br>ROC-AUC %.3f", labels, scores), hoverinfo = "text") %>%
    layout(title = title, margin = list(t = 90, l = 10), xaxis = list(title = "Score (0.5 = no relationship)", range = c(50, 100), tickvals = c(50, 60, 70, 80, 90, 100), ticktext = c("0.5", "0.6", "0.7", "0.8", "0.9", "1.0")),
           yaxis = list(title = "", automargin = TRUE))
}

# ---- 첫 주 분석 (RQ 1–3) 그림 -----------------------------------------------------
D1_WEEK_COLORS <- c("#A9CDB8", D1_SPREAD)   # 1–3일 / 4–7일

# 막대 두세 개 비교. labels 순서 그대로 왼쪽부터.
d1_columns <- function(labels, values, text, colors, title, xtitle, ytitle) {
  plot_ly(x = factor(labels, levels = labels), y = values, type = "bar", marker = list(color = colors),
          text = text, textposition = "outside", cliponaxis = FALSE, hovertext = paste0(labels, "<br>", text), hoverinfo = "text") %>%
    layout(title = title, margin = list(t = 60), xaxis = list(title = xtitle),
           yaxis = list(title = ytitle, range = c(0, 1.2 * max(values))), showlegend = FALSE)
}

# 차이(점)와 그럴듯한 범위(선). 세로 점선 0 = 차이 없음.
d1_range <- function(labels, est, lo, hi, fmt, title, xtitle) {
  f <- factor(labels, levels = rev(labels))
  plot_ly(y = f, x = est, type = "scatter", mode = "markers+text", marker = list(size = 13, color = D1_SPREAD),
          error_x = list(type = "data", symmetric = FALSE, array = hi - est, arrayminus = est - lo, color = "#A9CDB8", thickness = 3),
          text = sprintf(fmt, est), textposition = "top center", cliponaxis = FALSE,
          hovertext = sprintf(paste0("%s<br>Difference ", fmt, " (range ", fmt, " to ", fmt, ")"), labels, est, lo, hi), hoverinfo = "text") %>%
    layout(title = title, margin = list(t = 60, l = 10),
           xaxis = list(title = xtitle, range = c(min(0, lo), max(hi)) + c(-0.12, 0.12) * (max(hi) - min(0, lo)), zeroline = FALSE),
           yaxis = list(title = "", automargin = TRUE),
           shapes = list(list(type = "line", x0 = 0, x1 = 0, yref = "paper", y0 = 0, y1 = 1, line = list(dash = "dot", color = "#888"))))
}

d1w_model_labels <- c("No conditions held equal", "+ First-day streams and first market", "+ Artist's previous songs", "+ Label")
d1w_auc_labels <- c("① First-week chart days only",
                    "② Day-one conditions only<br>(streams, first market, artist history, label)",
                    "③ ② + first-week chart days",
                    "④ ② + new countries entered on days 2–7",
                    "⑤ ④ + first-week chart days")

# Data 1 탭에만 적용하는 양식 (다른 탭에는 영향 없음)
D1_CSS <- "
.d1-page { max-width: 1080px; margin: 0 auto; padding-bottom: 80px; color: #26312B; }
.d1-block { padding: 96px 0 24px; border-top: 1px solid #E5EAE7; }
.d1-block.first { padding-top: 48px; border-top: 0; }
.d1-block h2 { margin: 0 0 40px; font-weight: 700; }
.d1-block h3 { margin: 80px 0 32px; font-weight: 700; }
.d1-block h3.d1-section { margin: 48px 0 22px; font-weight: 700; }
.d1-block h3.d1-section:first-of-type { margin-top: 0; }
.d1-block .d1-chart { margin: 20px 0 32px; min-width: 0; }
.d1-audio-result-row { display: grid; grid-template-columns: minmax(0, 1fr) 180px; gap: 20px; align-items: center; }
.d1-expansion-result-row .d1-chart { margin-top: 14px; }
.d1-audio-result { padding: 12px 0; }
.d1-audio-result-label { color: #666; font-size: 14px; line-height: 1.45; }
.d1-audio-result-value { font-size: 34px; font-weight: 700; line-height: 1.2; margin: 16px 0; }
.d1-audio-result-unit { color: #666; font-size: 14px; line-height: 1.45; }
.d1-audio-result-detail { color: #687B70; font-size: 12px; line-height: 1.45; margin-top: 12px; }
.d1-audio-result-positive { color: #B68C20; }
.d1-audio-result-negative { color: #C47878; }
.d1-audio-result-neutral { color: #166345; }
@media (max-width: 900px) { .d1-audio-result-row { grid-template-columns: 1fr; gap: 0; } .d1-audio-result { padding: 0 0 24px; } }
.d1-block .form-group { margin-bottom: 22px; }
.d1-block .plotly.html-widget { max-width: 100%; }
.d1-page p.d1-key { font-size: 19px; margin-top: 32px; color: #0A3D2A; }
.d1-page .help-block { font-size: 13px; margin-top: 12px; }
.d1-page .well { background: #F4F8F5; border: 0; box-shadow: none; padding: 24px 28px; }
.d1-page .well h2 { margin: 8px 0 0; }
.d1-page .well h3 { margin: 8px 0; }
.d1-page .gtitle { fill: #0A3D2A !important; font-weight: 700 !important; }
.d1-page.d1-audio-page .gtitle { fill: #000 !important; font-family: Arial, sans-serif !important; font-size: 17px !important; }
.d1-page details { margin: 16px 0; }
.d1-transition { display: flex; align-items: center; gap: 30px; margin: 68px 0 0; padding: 32px 38px; background: #F0F7F2; border-left: 4px solid #4C9270; border-radius: 8px; }
.d1-transition h2 { margin: 0 0 10px; color: #0A3D2A; font-size: 26px; font-weight: 700; }
.d1-transition p { margin: 0; max-width: 670px; line-height: 1.65; }
.d1-transition svg { width: 180px; min-width: 120px; height: 46px; margin-left: auto; }
@media (max-width: 700px) { .d1-transition { padding: 26px 24px; } .d1-transition svg { display: none; } }
"
d1_note <- function(...) helpText(...)
d1_key <- function(...) p(class = "d1-key", ...)
d1_block <- function(title, ..., first = FALSE) div(class = paste("d1-block", if (first) "first"), h2(title), ...)
d1_stat <- function(title, value) column(4, wellPanel(h4(title), h2(value)))

# ---- 화면 ------------------------------------------------------------------------
data1_ui <- function() {
  if (!d1_ready) return(tagList(h3("Data 1 결과 파일(data1/data1_story.rds, data1_firstweek.rds)을 찾을 수 없습니다.")))
  g <- W$groups; m4 <- W$models[4, ]; q <- W$quiet_fit; r <- W$recon; au <- W$auc
  sp <- W$spread$mean_cumulative_markets[c(1, 7, 90)]
  all_n <- fmt_int(sum(r$tracks))
  div(class = "d1-page",
    tags$style(HTML(D1_CSS)),

    d1_block("오래 남아서 퍼지는 걸까, 처음부터 반응이 컸던 곡이라 둘 다 일어난 걸까?", first = TRUE,
      fluidRow(
        d1_stat("분석한 곡", fmt_int(W$n)),
        d1_stat("새 나라 진입: 첫 주 1–3일", sprintf("%.1f%%", 100 * g$any_new[1])),
        d1_stat("새 나라 진입: 첫 주 4–7일", sprintf("%.1f%%", 100 * g$any_new[2]))),
      d1_note("새 나라: 8–90일째에 처음 차트에 오른 나라")),

    d1_block("오래 남은 곡이 더 퍼진다, 당연한 소리일까?",
      plotlyOutput("d1w_recon", height = "380px"),
      d1_key(sprintf("그냥 비교하면 평균 %.1f → %.1f곳, 하지만 한가운데 곡(중앙값)은 그대로 %g곳", r$mean_markets[1], r$mean_markets[4], r$median_markets[4])),
      d1_note(sprintf("전체 곡 %s곡(팀 분석) · 단순 비교 · 같은 90일 안이라 무엇이 먼저인지 알 수 없음", all_n)),
      h3("그래서 첫 7일과 그 뒤를 나눴습니다"),
      plotlyOutput("d1w_spread", height = "380px"),
      d1_key(sprintf("곡당 평균 진입 국가: 첫날 %.2f곳 → 7일 %.2f곳 → 90일 %.2f곳", sp[1], sp[2], sp[3])),
      d1_note(sprintf("전체 곡 %s곡(팀 분석) · 아래 RQ 1–3은 신곡의 첫 7일과 8–90일을 비교", all_n))),

    d1_block("RQ 1 · Do songs that stay longer on their first country's chart in the first week also reach more other countries?",
      h3("Songs that stayed 1–3 days vs 4–7 days on their first country's chart in the first week", style = "margin-top:0"),
      plotlyOutput("d1w_group_mean", height = "400px"),
      d1_key(sprintf("Average new countries: %.2f → %.2f", g$mean[1], g$mean[2])),
      d1_note(sprintf("%s new releases", fmt_int(W$n))),
      h3("Could it be because they started under different conditions?"),
      plotlyOutput("d1w_models", height = "380px"),
      d1_key(sprintf("Even among similar songs the difference remains: %+.3f → %+.3f countries per day", W$models$est[1], m4$est))),

    d1_block("RQ 2 · What changes when first-week diffusers are excluded?",
      p("We estimate the adjusted association separately among tracks with no new-country entry on days 2–7."),
      fluidRow(column(5, plotlyOutput("d1w_early", height = "380px")), column(7, plotlyOutput("d1w_quiet", height = "380px"))),
      d1_key(sprintf("Adjusted estimates: %+.3f overall versus %+.3f without first-week diffusion", m4$est, q$est)),
      p(sprintf("Descriptive new-release cohort: %s tracks (%.0f%%) had first-week diffusion. Later entry occurred in %.0f%% of these tracks versus %.1f%% of the other tracks.",
                fmt_int(W$early$n[2]), 100 * W$early$n[2] / sum(W$early$n), 100 * W$early$any_new[2], 100 * W$early$any_new[1])),
      d1_note("Separate populations: a smaller association does not establish why tracks spread or measure a causal mediation percentage.")),

    d1_block("RQ 3 · If we know these conditions, do first-week chart days help prediction?",
      fluidRow(column(7, plotlyOutput("d1w_auc", height = "400px")), column(5, plotlyOutput("d1w_gain", height = "400px"))),
      d1_key(sprintf("ROC-AUC %.3f → %.3f; once spread on days 2–7 is also known, %.3f → %.3f", au$auc[2], au$auc[3], au$auc[4], au$auc[5]))),

    d1_block("정리: 오래 남는 것은 영향을 덜 주고, 대부분은 처음부터 반응이 컸던 곡에서 나온 결과입니다",
      tags$ul(
        tags$li(sprintf("첫날 재생 수·시작 나라·아티스트·음반사가 비슷한 곡끼리 비교해도, 첫 주에 하루 더 머문 곡은 새 나라에 %.3f곳 더 갔습니다.", m4$est)),
        tags$li(sprintf("그런데 첫 주(2–7일)에 이미 다른 나라로 퍼진 곡을 빼면 그 차이는 %.3f곳으로, 약 %s로 줄어듭니다.", q$est, d1_pct(q$est / m4$est))),
        tags$li(sprintf("퍼질 곡을 가려내는 힘(ROC-AUC)은 첫날 조건만으로 %.3f이고, 첫 주 차트 체류일을 더하면 %+.3f 늘어납니다.", au$auc[2], W$gain$diff[1]))),
      d1_note("처음부터 반응이 컸던 곡: 첫날 재생 수가 많거나 아티스트·음반사의 뒷받침이 있던 곡. 우리가 맞춘 조건은 이 범위까지입니다.")),

    div(class = "d1-transition",
      div(h2("Turning to the Music Itself"),
          p("We have examined popularity and diffusion through chart behaviour.", br(),
            "How are audio features associated with popularity and international diffusion?")),
      tags$svg(`viewBox` = "0 0 220 44", `aria-hidden` = "true",
        tags$path(d = "M2 22 H28 L37 16 L46 30 L57 6 L68 38 L79 18 L90 25 L101 11 L112 33 L123 19 L134 25 L145 4 L156 40 L167 16 L178 27 L188 22 H218",
                  fill = "none", stroke = "#4C9270", `stroke-width` = "2.5", `stroke-linecap` = "round", `stroke-linejoin` = "round"))),

    d1_block("1. Do songs that spread internationally have distinct audio features?",
    h3("① PCA and Interpretation", class = "d1-section"),
    d1_key(sprintf("%s songs analysed · %s PCA input features",
      fmt_int(nrow(audio$songs)), fmt_int(D1$audio_counts$raw_features))),
    div(class = "d1-chart", plotlyOutput("di_variance", height = "390px")),
    selectInput("di_pc", "Select a principal component", choices = audio_pc, selected = "PC1"),
    div(class = "d1-chart", plotlyOutput("di_loading_family", height = "480px")),
    d1_note("Frequency bands are measured separately, so frequency-related features are numerous.", br(),
            "When the dark bar is proportionally longer than the light bar, that feature category contributes more to the selected PC than its feature count would suggest."),
    h3("② Comparing Diffused and Non-diffused Songs", class = "d1-section"),
    fluidRow(column(4, selectInput("d1_ax_x", "X-axis", d1_pc_choices, "PC1")),
             column(4, selectInput("d1_ax_y", "Y-axis", d1_pc_choices, "PC2")),
             column(4, checkboxInput("d1_audio_single", "Songs charting in only one country during the first week", FALSE))),
    div(class = "d1-chart", plotlyOutput("d1_sound_map", height = "500px")),
    d1_note("A diffused song entered at least one additional country chart on days 8–90."),
    d1_key("In the visualised principal-component space, diffused and non-diffused songs are not clearly separated."),
    d1_note("We next examine individual audio features.")),

    d1_block("2. Which audio features are associated with popularity and international diffusion?",
    h3("① Audio Features and Global Popularity", class = "d1-section"),
    div(class = "d1-audio-result-row",
      div(class = "d1-chart", plotlyOutput("di_global_forest", height = "540px")),
      div(class = "d1-audio-result",
        div(class = "d1-audio-result-label", "Global popularity", br(), "Onset rate"),
        div(class = "d1-audio-result-value d1-audio-result-positive", "+41%"),
        div(class = "d1-audio-result-unit", "90-day Global chart streams"),
        div(class = "d1-audio-result-detail", "Per 1 SD increase · FDR q=0.028"))),
    d1_note("Eleven representative audio features with 95% confidence intervals. A one-standard-deviation higher Onset rate was associated with approximately 41% higher 90-day Global chart streams (FDR q=0.028).", br(), "Onset rate measures how often new notes or rhythmic events begin."),
    div(class = "d1-chart", plotlyOutput("di_global_onset", height = "390px")),
    h3("② Audio Features and International Diffusion", class = "d1-section"),
    fluidRow(column(4, selectInput("di_sample", "Analysis sample", c("All songs" = "전체 곡", "Songs charting in only one country during the first week" = "첫 주 1개국 차트 곡"))), column(4, selectInput("di_outcome", "Outcome", c("Number of additional countries among entrants" = "진입곡의 추가 국가 수", "Entry into a new country" = "새 국가 진입 여부"), selected = "진입곡의 추가 국가 수")), column(4, selectInput("di_stage", "Covariate adjustment", c("Background factors" = "배경 보정", "Including first-week chart behaviour" = "첫 주 반응 추가"), selected = "첫 주 반응 추가"))),
    div(class = "d1-audio-result-row d1-expansion-result-row",
      div(class = "d1-chart", plotlyOutput("di_expansion_forest", height = "540px")),
      uiOutput("di_expansion_metric")), uiOutput("di_expansion_result"),
    d1_note("After adjusting for first-week chart behaviour, spectral brightness was negatively associated with the number of additional countries among songs that entered a new country chart.", br(), "No audio feature was significant for entry into a new country after FDR correction."),
    h3("③ What Helps Predict International Diffusion?", class = "d1-section"),
    selectInput("di_cv_sample", "Prediction sample", c("All songs" = "전체 곡", "Songs charting in only one country during the first week" = "첫 주 1개국 차트 곡"), selected = "전체 곡"),
    div(class = "d1-chart", plotlyOutput("di_cv", height = "460px")),
    d1_note("Artist-grouped 5-fold Cross-validation. ROC-AUC measures ranking discrimination; PR-AUC evaluates detection of the less common entry events."),
    bridge("Adding first-week chart behaviour improved predictive performance, whereas adding audio features provided no clear additional improvement.")),

  )
}

# ---- 서버 ------------------------------------------------------------------------
data1_server <- function(input, output, session) {
  insight_server(input, output)
  if (!d1_ready) return(invisible(NULL))

  # RQ 1
  output$d1w_spread <- renderPlotly({
    z <- W$spread
    plot_ly(z, x = ~calendar_day, y = ~mean_cumulative_markets, type = "scatter", mode = "lines", line = list(color = D1_SPREAD, width = 3),
            text = ~sprintf("%d일째: 곡당 평균 %.2f곳", calendar_day, mean_cumulative_markets), hoverinfo = "text") %>%
      layout(title = sprintf("곡당 평균 들어간 나라 수 (누적, n=%s곡)", fmt_int(z$cohort_tracks[1])), margin = list(t = 50),
             xaxis = list(title = "처음 차트에 오른 날부터 며칠째 (첫날 = 1)", tickvals = c(1, 7, 30, 60, 90)),
             yaxis = list(title = "나라 수"),
             shapes = list(list(type = "line", x0 = 7, x1 = 7, yref = "paper", y0 = 0, y1 = 1, line = list(dash = "dot", color = D1_STAY))))
  })
  d1w_days <- "Days on the first country's chart in week 1 (of 7)"
  output$d1w_group_mean <- renderPlotly({
    g <- W$groups
    d1_columns(c("1–3 days", "4–7 days"), g$mean, sprintf("%.2f countries (%s songs)", g$mean, fmt_int(g$n)), D1_WEEK_COLORS,
               "New countries entered on days 8–90 (average)", d1w_days, "Number of countries")
  })
  output$d1w_recon <- renderPlotly({
    r <- W$recon
    x <- factor(paste0(c("1–7", "8–30", "31–60", "61–90"), "일"), levels = paste0(c("1–7", "8–30", "31–60", "61–90"), "일"))
    plot_ly(x = x, y = r$mean_markets, type = "bar", name = "평균", marker = list(color = D1_SPREAD),
            text = sprintf("%.1f", r$mean_markets), textposition = "outside", cliponaxis = FALSE,
            hovertext = sprintf("%s: 평균 %.1f곳 (%s곡)", x, r$mean_markets, fmt_int(r$tracks)), hoverinfo = "text") %>%
      add_trace(y = r$median_markets, name = "한가운데 곡 (중앙값)", marker = list(color = "#A9CDB8"),
                text = sprintf("%g", r$median_markets), hovertext = sprintf("%s: 중앙값 %g곳", x, r$median_markets)) %>%
      layout(barmode = "group", title = "차트에 남은 날별 들어간 나라 수", margin = list(t = 50, b = 90),
             xaxis = list(title = "90일 중 차트에 있던 날"), yaxis = list(title = "나라 수", range = c(0, 1.2 * max(r$mean_markets))),
             legend = list(orientation = "h", y = -0.28, x = 0))
  })
  # RQ 2
  output$d1w_models <- renderPlotly({
    z <- W$models
    d1_range(d1w_model_labels, z$est, z$lo, z$hi, "%+.3f", "Difference in new countries per extra day in the first week", "Difference in new countries on days 8–90")
  })
  output$d1w_early <- renderPlotly({
    z <- W$early
    d1_columns(c("Had not spread", "Already spread"), 100 * z$any_new, sprintf("%.1f%% (of %s songs)", 100 * z$any_new, fmt_int(z$n)), c(D1_GRAY, D1_SPREAD),
               "Songs that entered a new country on days 8–90", "Entered another country on days 2–7", "Share of songs (%)")
  })
  output$d1w_quiet <- renderPlotly({
    z <- rbind(W$models[4, c("est", "lo", "hi")], W$quiet_fit)
    d1_range(c(sprintf("All (%s songs)", fmt_int(W$n_same)), sprintf("Not spread on days 2–7 (%s songs)", fmt_int(W$n_quiet))),
             z$est, z$lo, z$hi, "%+.3f", "Difference per extra day (all conditions held equal)", "Difference in new countries")
  })

  # RQ 3
  output$d1w_auc <- renderPlotly({
    d1_score_bars(d1w_auc_labels, W$auc$auc, c(D1_GRAY, D1_GRAY, D1_SPREAD, D1_GRAY, D1_SPREAD),
                  sprintf("How well can we pick the songs that<br>reach a new country? (%s new releases)", fmt_int(W$n_auc)))
  })
  output$d1w_gain <- renderPlotly({
    z <- W$gain
    d1_range(c("Added to day-one conditions", "When early spread is also known"), 100 * z$diff, 100 * z$lo, 100 * z$hi, "%+.1f",
             "How much does the score rise when first-week chart days are added?", "Score increase (pp)")
  })

  # 더 알아보기: 소리 지도
  d1_audio <- reactive(if (isTRUE(input$d1_audio_single)) D1$audio[D1$audio$one_country, ] else D1$audio)
  output$d1_sound_map <- renderPlotly({
    a <- d1_audio(); req(input$d1_ax_x, input$d1_ax_y)
    fig <- plot_ly()
    groups <- list(list(0, "Non-diffused songs", D1_GRAY, 0.45), list(1, "Diffused songs", D1_SPREAD, 0.9))
    for (g in groups) {
      d <- a[a$expanded == g[[1]], ]
      fig <- fig %>% add_trace(type = "scattergl", mode = "markers", x = d[[input$d1_ax_x]], y = d[[input$d1_ax_y]],
                               name = sprintf("%s (%s)", g[[2]], fmt_int(nrow(d))),
                               marker = list(size = 7, color = g[[3]], opacity = g[[4]], line = list(color = "white", width = 0.5)),
                               text = sprintf("%s · %s<br>New countries on days 8–90: %d", d$title, d$artist, d$new_after), hoverinfo = "text")
    }
    # 소리가 아주 특이한 몇 곡 때문에 나머지가 한쪽에 몰리지 않도록, 가운데 99% 곡이 보이게 축 범위를 잡는다.
    span <- function(v) { q <- stats::quantile(v, c(0.005, 0.995)); q + c(-1, 1) * 0.08 * diff(q) }
    rx <- span(a[[input$d1_ax_x]]); ry <- span(a[[input$d1_ax_y]])
    fig %>% layout(title = "PCA Map of Audio Features", margin = list(t = 50, b = 100),
                   xaxis = list(title = input$d1_ax_x, zeroline = FALSE, range = rx),
                   yaxis = list(title = input$d1_ax_y, zeroline = FALSE, range = ry),
                   legend = list(orientation = "h", y = -0.2, x = 0))
  })
  # 전체 차트 곡의 시간 분리 검증 ROC-AUC
  output$d1_score_big <- renderPlotly({
    d1_score_bars(c("Day-one information", "+ first-week chart days", "+ new countries in week one", "+ both first-week measures"),
                  D1$predict_big$score, c(D1_GRAY, D1_SPREAD, D1_SPREAD, D1_SPREAD),
                  "All chart songs: validation on early-2018 songs") %>%
      layout(xaxis = list(title = "ROC-AUC (0.5 = chance ranking)", range = c(50, 100), tickvals = c(50, 60, 70, 80, 90, 100), ticktext = c("0.5", "0.6", "0.7", "0.8", "0.9", "1.0")))
  })

}
