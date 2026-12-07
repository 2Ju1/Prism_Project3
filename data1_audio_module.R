# Data 1 audio section. Uses the same exported analysis results as the public Streamlit app.
# Run from integrated_preview; no PCA or regression is fitted on a Shiny request.
audio_data_dir <- normalizePath(file.path("data1_audio"), winslash = "/", mustWork = TRUE)
audio_read <- function(name) {
  path <- file.path(audio_data_dir, name)
  read.csv(if (grepl("\\.gz$", name)) gzfile(path) else path,
           fileEncoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)
}
audio <- list(
  songs = audio_read("songs_v2.csv.gz"),
  loadings = audio_read("loadings_v2.csv.gz"),
  artist = audio_read("artist_dist_v2.csv"),
  cv = audio_read("cv_results_v2.csv"),
  cv_single = audio_read("cv_results_single_v2.csv"),
  forest = audio_read("forest_v2.csv"),
  forest_single = audio_read("forest_single_v2.csv"),
  count = audio_read("count_forest_v2.csv"),
  count_single = audio_read("count_forest_single_v2.csv"),
  global = audio_read("global_feature_results_v2.csv"),
  onset = audio_read("global_onset_effect_v2.csv"),
  variance = audio_read("variance.csv"),
  summary = jsonlite::fromJSON(file.path(audio_data_dir, "summary_v2.json"), simplifyVector = TRUE)
)
audio_features <- c(
  "lowlevel.average_loudness" = "Average loudness",
  "rhythm.danceability" = "Danceability",
  "rhythm.bpm" = "Tempo (BPM)",
  "lowlevel.spectral_centroid.mean" = "Spectral centroid (brightness)",
  "lowlevel.spectral_entropy.mean" = "Spectral entropy",
  "lowlevel.spectral_flux.mean" = "Spectral flux",
  "lowlevel.spectral_rolloff.mean" = "Spectral roll-off",
  "lowlevel.zerocrossingrate.mean" = "Zero-crossing rate",
  "rhythm.onset_rate" = "Onset rate",
  "tonal.chords_changes_rate" = "Chord change rate",
  "tonal.tuning_diatonic_strength" = "Diatonic strength"
)
audio_green <- "#166345"; audio_gold <- "#E5AA24"; audio_light <- "#A8CDBB"
audio_coral <- "#C47878"; audio_purple <- "#8C83B8"
audio_k <- audio$variance$pc[which(audio$variance$cumulative >= .9)[1]]
audio_pc <- paste0("PC", seq_len(audio_k))
audio_artist_names <- stats::setNames(audio$artist$artist, audio$artist$artist_name)
audio_family <- function(x) {
  ifelse(startsWith(x, "rhythm."), "Rhythm",
  ifelse(startsWith(x, "tonal."), "Harmony and tonality",
  ifelse(grepl("melbands", x), "Mel frequency bands",
  ifelse(grepl("barkbands", x), "Bark frequency bands",
  ifelse(grepl("erbbands", x), "ERB frequency bands",
  ifelse(startsWith(x, "lowlevel.spectral_"), "Spectral features", "Other audio features"))))))
}
audio_label <- function(x) {
  result <- unname(audio_features[x])
  missing <- is.na(result)
  result[missing] <- x[missing]
  result <- sub("lowlevel.spectral_energyband_high.mean", "고음역 에너지 · 평균", result, fixed = TRUE)
  result <- sub("lowlevel.spectral_energyband_high.stdev", "고음역 에너지 · 변동", result, fixed = TRUE)
  result <- sub("lowlevel.hfc.mean", "고주파 성분 · 평균", result, fixed = TRUE)
  result <- sub("lowlevel.hfc.stdev", "고주파 성분 · 변동", result, fixed = TRUE)
  result <- sub("^lowlevel\\.", "", result)
  result
}
audio_layout <- function(p, height = 360, margin = list(l = 120, r = 45, t = 115, b = 95)) {
  plotly::layout(p, paper_bgcolor = "white", plot_bgcolor = "white",
    font = list(family = "Arial", color = "#0D3D2D"),
    margin = margin)
}
audio_note <- function(...) shiny::p(style = "color:#52685b;font-size:14px;", ...)
audio_summary_num <- function(x) format(x, big.mark = ",", trim = TRUE)
audio_relation <- function(q, value, baseline) {
  ifelse(!is.na(q) & q < .05,
    ifelse(value < baseline, "Significant negative association", "Significant positive association"), "Not statistically significant")
}
audio_forest <- function(x, value, low, high, baseline, size = 11) {
  x$relation <- audio_relation(x$q, x[[value]], baseline)
  levels <- c("Significant positive association", "Significant negative association", "Not statistically significant")
  colors <- c(audio_gold, audio_coral, audio_green)
  p <- plotly::plot_ly()
  for (i in seq_along(levels)) {
    y <- x[x$relation == levels[i], , drop = FALSE]
    if (!nrow(y)) {
      p <- plotly::add_markers(p, x = baseline,
        y = factor(x$label[1], levels = x$label), visible = "legendonly",
        name = levels[i], marker = list(size = size, color = colors[i]),
        hoverinfo = "skip", showlegend = TRUE)
    } else {
      p <- plotly::add_markers(p, x = y[[value]],
        y = factor(y$label, levels = x$label), name = levels[i],
        marker = list(size = size, color = colors[i]),
        error_x = list(type = "data", symmetric = FALSE, color = colors[i], thickness = 1.5,
          array = y[[high]] - y[[value]], arrayminus = y[[value]] - y[[low]]),
        text = sprintf("%s<br>Ratio/change %.2f<br>95%% CI %.2f–%.2f<br>q=%.3f",
          y$label, y[[value]], y[[low]], y[[high]], y$q),
        hovertemplate = "%{text}<extra></extra>")
    }
  }
  plotly::layout(p, legend = list(orientation = "h", y = 1.05, x = 0))
}

insight_ui <- function() shiny::tagList(
  shiny::hr(),
  shiny::h2("음향 특성과 글로벌 인기·확산"),
  audio_note("2017-01-01 ~ 2018-12-31 · Spotify Daily Charts × Music4All-Onion Essentia"),
  shiny::fluidRow(
    lapply(list(c("분석 곡", nrow(audio$songs)), c("아티스트", length(unique(audio$songs$artist))),
                c("원본 음향 열", 1024), c("PCA 사용 열", nrow(audio$loadings)),
                c("90% 보존 PC", audio_k)), function(x)
      shiny::column(2, shiny::wellPanel(shiny::strong(x[1]), shiny::h3(audio_summary_num(as.numeric(x[2]))))))
  ),
  audio_note(sprintf("2017–2018 차트 곡 %s곡 중 음향 ID 매칭 %s곡 (%.1f%%); 90일 관측·분석 조건 적용 후 %s곡",
    audio_summary_num(audio$summary$chart_tracks), audio_summary_num(audio$summary$matched_tracks),
    100 * audio$summary$matched_tracks / audio$summary$chart_tracks, audio_summary_num(nrow(audio$songs)))),
  shiny::h3("공통 음향 PCA"),
  shiny::fluidRow(
    shiny::column(7, plotly::plotlyOutput("di_variance", height = "350px")),
    shiny::column(5, shiny::selectInput("di_pc", "어떤 주성분을 볼까요?",
      choices = paste0("PC", seq_len(audio_k)), selected = "PC1"),
      plotly::plotlyOutput("di_loading_family", height = "350px"))
  ),
  shiny::uiOutput("di_loading_note"),
  shiny::h4("개별 변수 절대 loading 상위 10개"),
  plotly::plotlyOutput("di_loading_top", height = "470px"),
  shiny::tags$details(shiny::tags$summary("전체 개별 변수 loading 검색·확인"),
    shiny::textInput("di_loading_search", "변수명 검색", placeholder = "원본 변수명 또는 한글 설명"),
    shiny::div(style = "max-height:500px;overflow:auto;", shiny::tableOutput("di_loading_detail")),
    audio_note("loading의 +/−는 PC 축의 방향이며 좋고 나쁨을 뜻하지 않습니다.")),
  shiny::tabsetPanel(
    shiny::tabPanel("1. 아티스트 안의 인기곡",
      shiny::h3("같은 아티스트의 인기곡은 비슷한 소리일까?"),
      audio_note(sprintf("아티스트 내부 Global 90일 차트 스트리밍으로 순위를 구분 · %s명 · 거리는 전체 PC에서 계산",
        audio$summary$artist_test$artists)),
      shiny::selectInput("di_artist", "아티스트", choices = audio_artist_names, selectize = TRUE),
      shiny::fluidRow(
        shiny::column(6, shiny::selectInput("di_artist_x", "가로축", choices = audio_pc, selected = "PC1")),
        shiny::column(6, shiny::selectInput("di_artist_y", "세로축", choices = audio_pc, selected = "PC2"))),
      plotly::plotlyOutput("di_artist_scatter", height = "420px"),
      audio_note("점 하나가 곡 하나입니다. 산점도는 고른 PC 두 개만, 거리 비교는 선택된 PC 전체를 사용합니다."),
      plotly::plotlyOutput("di_artist_box", height = "370px"),
      shiny::uiOutput("di_artist_result"),
      shiny::tags$details(shiny::tags$summary("분석 기준"),
        audio_note("아티스트별 매칭 곡 5개 이상, 상·하위 각 2개 이상인 경우를 비교합니다. Global 미진입곡의 관측 스트리밍 0은 실제 전체 재생 수 0을 뜻하지 않습니다. 검정 단위는 곡 쌍이 아니라 아티스트입니다."))),
    shiny::tabPanel("2. 글로벌 인기곡의 소리",
      shiny::h3("글로벌 인기곡은 같은 소리를 공유할까?"),
      audio_note(sprintf("Global 차트 진입 %s곡의 관측 스트리밍 순위로 4등분 · 미진입 %s곡은 별도",
        audio$summary$global_entered, nrow(audio$songs) - audio$summary$global_entered)),
      plotly::plotlyOutput("di_global_heat", height = "480px"),
      shiny::uiOutput("di_global_groups"),
      shiny::h4("어떤 음향 변수가 Global 차트 성과와 관련됐을까?"),
      plotly::plotlyOutput("di_global_forest", height = "480px"),
      shiny::uiOutput("di_global_result"),
      shiny::h4("소리 시작 빈도에 따른 스트리밍 차이"),
      plotly::plotlyOutput("di_global_onset", height = "340px"),
      audio_note("가로축은 새로운 음이나 박자가 시작되는 빈도로 BPM과 다릅니다. 0은 표본 평균입니다. 선은 연도·최초 시장을 고려한 상대적 관련성, 옅은 영역은 95% 신뢰구간입니다. 관측 범위의 가운데 90%만 표시했습니다."),
      shiny::tags$details(shiny::tags$summary("분석 기준"),
        audio_note("Global 차트에서 관측된 90일 누적 스트리밍으로 인기 순위를 매겼습니다. 미진입곡은 하위 25%와 구분합니다."))),
    shiny::tabPanel("3. 새 국가로의 확산",
      shiny::h3("음향 정보가 새 국가 진입을 설명할까?"),
      shiny::selectInput("di_sample", "분석 표본", c("전체 곡", "첫 주 1개국 차트 곡")),
      shiny::radioButtons("di_outcome", "결과", c("새 국가 진입 여부", "진입곡의 추가 국가 수"), inline = TRUE),
      shiny::radioButtons("di_stage", "보정 수준", c("배경 보정", "첫 주 반응 추가"), inline = TRUE),
      plotly::plotlyOutput("di_expansion_forest", height = "480px"),
      shiny::uiOutput("di_expansion_result"),
      shiny::h4("새 국가 진입 여부 예측 성능"),
      plotly::plotlyOutput("di_cv", height = "350px"),
      shiny::uiOutput("di_cv_result"),
      shiny::tags$details(shiny::tags$summary("모형과 한계"),
        audio_note("A=연도·최초 시장, B=A+첫 주 차트 반응, C=B+대표 음향 11개, D=B+학습 자료에서 계산한 전체 음향 PCA. 예측 성능은 진입 여부만 평가했습니다. 회귀 신뢰구간은 아티스트 군집을 보정하지 않았습니다.")))
  ),
  audio_note("차트·음향 자료에 모두 매칭되고 90일 관측 조건을 만족한 곡만 포함합니다. 결과를 전체 차트 곡이나 최근 음악 전체에 일반화할 수 없습니다.")
)

insight_server <- function(input, output) {
  songs <- audio$songs
  output$di_variance <- plotly::renderPlotly({
    v <- audio$variance
    p <- plotly::plot_ly(v, x = ~pc, y = ~I(cumulative * 100), type = "scatter",
      mode = "lines", line = list(color = audio_green, width = 3),
      hovertemplate = "%{x} PCs · cumulative %{y:.1f}%<extra></extra>")
    p <- plotly::layout(p, title = "Cumulative Explained Variance of Audio Features", xaxis = list(title = "Number of principal components",
      tickvals = sort(unique(c(1, audio_k, seq(200, max(v$pc), 200)))),
      range = c(0, max(v$pc))),
      yaxis = list(title = "Cumulative explained variance (%)", range = c(0, 102)),
      shapes = list(list(type = "line", x0 = 0, x1 = max(v$pc), y0 = 90, y1 = 90,
        line = list(color = audio_gold, dash = "dash")),
        list(type = "line", x0 = audio_k, x1 = audio_k, y0 = 0, y1 = 90,
          line = list(color = "#0D3D2D", dash = "dot"))),
      annotations = list(list(x = audio_k, y = 90, text = sprintf("%s PCs · %.1f%%",
        audio_k, 100 * v$cumulative[audio_k]), showarrow = TRUE, ax = 65, ay = 22)))
    audio_layout(p, 350)
  })
  loading <- shiny::reactive({
    shiny::req(input$di_pc)
    x <- data.frame(feature = audio$loadings$feature, value = audio$loadings[[input$di_pc]])
    x$family <- audio_family(x$feature)
    x$contribution <- 100 * x$value^2 / sum(x$value^2)
    x
  })
  output$di_loading_family <- plotly::renderPlotly({
    x <- loading()
    g <- stats::aggregate(contribution ~ family, x, sum)
    g$n <- as.integer(table(x$family)[g$family])
    g$input_share <- 100 * g$n / nrow(x)
    g <- g[order(-g$contribution), ]
    p <- plotly::plot_ly()
    p <- plotly::add_bars(p, x = g$input_share, y = g$family,
      orientation = "h", name = "Share of input features", marker = list(color = audio_light),
      text = sprintf("%.1f%%", g$input_share), textposition = "outside", textfont = list(size = 12),
      hovertemplate = "%{y}<br>Share of input features %{x:.1f}%<extra></extra>")
    p <- plotly::add_bars(p, x = g$contribution, y = g$family,
      orientation = "h", name = paste("Share of", input$di_pc, "squared loadings"),
      marker = list(color = audio_green), text = sprintf("%.1f%%", g$contribution), textposition = "outside", textfont = list(size = 12),
      hovertemplate = "%{y}<br>Squared Loadings %{x:.1f}%<extra></extra>")
    audio_layout(plotly::layout(p,
      title = paste("Audio Feature Contributions to", input$di_pc),
      barmode = "group", legend = list(orientation = "h", y = -0.48, x = 0, yanchor = "top"),
      xaxis = list(title = "Share (%)",
        range = c(0, max(g$contribution, g$input_share) * 1.3)),
      yaxis = list(title = "", categoryorder = "array", categoryarray = rev(g$family))), 480, list(l = 195, r = 45, t = 85, b = 145))
  })
  output$di_loading_note <- shiny::renderUI({
    audio_note(sprintf("범주별 두 막대는 전처리 후 입력 변수 개수 비중과 %s의 제곱 loading 비중입니다. 각각 합계 100%%이며 인기나 확산에 미치는 영향이 아닙니다. 원본 1,024개 중 분석 가능한 %s개를 사용했고, PC %s개가 음향 분산의 %.1f%%를 보존합니다.",
      input$di_pc, nrow(audio$loadings), audio_k, 100 * audio$variance$cumulative[audio_k]))
  })
  output$di_loading_top <- plotly::renderPlotly({
    x <- loading()
    x <- x[order(-abs(x$value)), , drop = FALSE]
    x <- x[seq_len(min(10, nrow(x))), , drop = FALSE]
    x <- x[order(abs(x$value)), , drop = FALSE]
    p <- plotly::plot_ly(x, x = ~value, y = ~factor(feature, levels = feature),
      type = "bar", orientation = "h", marker = list(color = audio_green),
      text = ~sprintf("%+.3f", value), textposition = "outside",
      hovertemplate = "%{y}<br>loading %{x:+.4f}<extra></extra>")
    audio_layout(plotly::layout(p, xaxis = list(title = paste(input$di_pc, "loading (부호 유지)")),
      yaxis = list(title = "")), 470, list(l = 350, r = 70, t = 30, b = 60))
  })
  output$di_loading_detail <- shiny::renderTable({
    x <- loading()
    x <- x[order(-abs(x$value)), , drop = FALSE]
    term <- if (is.null(input$di_loading_search)) "" else trimws(input$di_loading_search)
    if (nzchar(term)) x <- x[grepl(term, x$feature, fixed = TRUE, ignore.case = TRUE) |
      grepl(term, audio_label(x$feature), fixed = TRUE, ignore.case = TRUE), , drop = FALSE]
    data.frame("음향 변수" = audio_label(x$feature), "PC 구성 비중 (%)" = round(x$contribution, 2),
      "방향" = ifelse(x$value >= 0, "+", "−"), "원래 loading" = round(x$value, 3),
      "원본 변수명" = x$feature, check.names = FALSE)
  }, rownames = FALSE)
  output$di_artist_scatter <- plotly::renderPlotly({
    shiny::req(input$di_artist, input$di_artist_x, input$di_artist_y)
    x <- songs[songs$artist == input$di_artist, ]
    x$hover <- sprintf("%s<br>Global 90일: %s<br>추가 국가: %s",
      x$track_name, audio_summary_num(x$global_streams_90d), x$new_countries_8_90)
    colors <- c("인기 상위" = audio_gold, "중간" = audio_light, "인기 하위" = audio_green)
    p <- plotly::plot_ly()
    for (group in names(colors)) {
      y <- x[x$artist_group == group, ]
      if (nrow(y)) p <- plotly::add_markers(p, x = y[[input$di_artist_x]],
        y = y[[input$di_artist_y]], name = group, text = y$hover,
        hovertemplate = "%{text}<extra></extra>",
        marker = list(size = 12, color = colors[[group]], line = list(color = "white", width = 1)))
    }
    audio_layout(plotly::layout(p, xaxis = list(title = input$di_artist_x),
      yaxis = list(title = input$di_artist_y)), 420)
  })
  output$di_artist_box <- plotly::renderPlotly({
    d <- audio$artist
    p <- plotly::plot_ly()
    for (type in c("hh", "hl", "ll")) {
      label <- c(hh = "인기–인기", hl = "인기–비인기", ll = "비인기–비인기")[[type]]
      p <- plotly::add_boxplot(p, y = d[[type]], name = label, boxpoints = "all",
        jitter = .35, pointpos = 0, text = d$artist_name,
        hovertemplate = "%{text}<br>평균 거리 %{y:.2f}<extra></extra>",
        marker = list(color = audio_green))
    }
    audio_layout(plotly::layout(p, yaxis = list(title = "아티스트별 평균 음향 거리")), 370)
  })
  output$di_artist_result <- shiny::renderUI({
    r <- audio$summary$artist_test
    audio_note(sprintf("인기–인기 거리는 인기–비인기보다 평균 %.2f만큼 %s. 95%% bootstrap 구간 %.2f~%.2f, 아티스트 내 순열검정 p=%.3f. 거리가 작을수록 소리가 비슷합니다.",
      abs(r$estimate), ifelse(r$estimate < 0, "가까웠습니다", "멀었습니다"),
      r$ci_low, r$ci_high, r$p))
  })
  output$di_global_heat <- plotly::renderPlotly({
    groups <- c("하위 25%", "25–50%", "50–75%", "상위 25%")
    x <- songs[songs$global_group != "Global 미진입", ]
    z <- sapply(groups, function(g) vapply(names(audio_features), function(f)
      mean(x[x$global_group == g, paste0("z_", gsub("\\.", "_", f))]), numeric(1)))
    axis_labels <- c("상위 75–100%", "상위 50–75%", "상위 25–50%", "상위 0–25%")
    p <- plotly::plot_ly(x = axis_labels, y = unname(audio_features), z = z, type = "heatmap",
      zmid = 0, colorscale = list(c(0, audio_light), c(.5, "#F7F9F7"), c(1, audio_gold)),
      hovertemplate = "%{x}<br>%{y}: %{z:.2f}<extra></extra>")
    audio_layout(plotly::layout(p, xaxis = list(title = "Global 스트리밍 순위"),
      yaxis = list(title = "", autorange = "reversed")), 480)
  })
  output$di_global_groups <- shiny::renderUI({
    groups <- c("하위 25%", "25–50%", "50–75%", "상위 25%")
    audio_note(paste(vapply(groups, function(g) sprintf("%s %s곡",
      g, sum(songs$global_group == g)), character(1)), collapse = " · "))
  })
  output$di_global_forest <- plotly::renderPlotly({
    x <- audio$global
    x$label <- unname(audio_features[x$feature])
    x <- x[order(x$percent), ]
    p <- audio_forest(x, "percent", "low_percent", "high_percent", 0, 12)
    audio_layout(plotly::layout(p, title = "Audio Features Associated with Global Chart Performance",
      xaxis = list(title = "Change in Global chart streams (%) per 1 SD increase",
        zeroline = TRUE, zerolinecolor = "#888"), yaxis = list(title = "")), 480)
  })
  output$di_global_result <- shiny::renderUI({
    x <- audio$global[audio$global$q < .05, ]
    if (!nrow(x)) return(audio_note("11개 변수의 다중검정을 보정한 뒤 뚜렷한 관계는 확인되지 않았습니다."))
    x <- x[which.min(x$q), ]
    audio_note(sprintf("%s가 1표준편차 높을 때 Global 90일 관측 스트리밍은 약 %.0f%% %s 관련됐습니다 (95%% 구간 %.0f~%.0f%%, q=%.3f).",
      x$label, abs(x$percent), ifelse(x$percent < 0, "낮게", "높게"),
      x$low_percent, x$high_percent, x$q))
  })
  output$di_global_onset <- plotly::renderPlotly({
    x <- audio$onset
    p <- plotly::plot_ly(x, x = ~x, y = ~high, type = "scatter",
      mode = "lines", line = list(width = 0), showlegend = FALSE, hoverinfo = "skip")
    p <- plotly::add_lines(p, y = x$low, line = list(width = 0),
      fill = "tonexty", fillcolor = "rgba(229,170,36,.20)", showlegend = FALSE, hoverinfo = "skip")
    p <- plotly::add_lines(p, y = x$relative, line = list(color = audio_gold, width = 3),
      showlegend = FALSE,
      text = sprintf("Onset rate %.2f SD<br>Relative to mean %+.1f%%", x$x, x$relative),
      hovertemplate = "%{text}<extra></extra>")
    audio_layout(plotly::layout(p, title = "Global Chart Streams by Onset Rate",
      xaxis = list(title = "Onset rate (standardised value)"),
      yaxis = list(title = "Difference in streams relative to the mean (%)",
        zeroline = TRUE, zerolinecolor = "#999")), 340)
  })
  expansion_forest <- shiny::reactive({
    limited <- identical(input$di_sample, "첫 주 1개국 차트 곡")
    count <- identical(input$di_outcome, "진입곡의 추가 국가 수")
    if (count) { if (limited) audio$count_single else audio$count
    } else { if (limited) audio$forest_single else audio$forest }
  })
  output$di_expansion_forest <- plotly::renderPlotly({
    shiny::req(input$di_stage)
    x <- expansion_forest()
    x <- x[x$stage == input$di_stage & is.finite(x$or) & is.finite(x$low) & is.finite(x$high), ]
    shiny::validate(shiny::need(nrow(x), "No regression results are available for these settings."))
    # The export uses underscores in normalized names; map by exact normalized keys.
    lookup <- stats::setNames(unname(audio_features), paste0("z_", gsub("\\.", "_", names(audio_features))))
    x$label <- unname(lookup[x$feature])
    x <- x[order(x$or), ]
    p <- audio_forest(x, "or", "low", "high", 1, 11)
    audio_layout(plotly::layout(p, title = "Audio Features and International Diffusion",
      xaxis = list(title = if (identical(input$di_outcome, "진입곡의 추가 국가 수"))
        "Incidence rate ratio (IRR) for additional countries" else "Odds ratio for new-country entry (OR)",
        type = "log"), yaxis = list(title = "")), 480)
  })
  output$di_expansion_result <- shiny::renderUI({
    shiny::req(input$di_stage)
    x <- expansion_forest(); x <- x[x$stage == input$di_stage & is.finite(x$q), ]
    sig <- x[x$q < .05, ]
    if (!nrow(sig)) return(audio_note("None of the 11 representative audio features meets the FDR threshold (q < 0.05) under these settings."))
    lookup <- stats::setNames(unname(audio_features), paste0("z_", gsub("\\.", "_", names(audio_features))))
    sig <- sig[which.min(sig$q), ]
    audio_note(sprintf("Strongest association under these settings: %s · ratio %.2f (95%% CI %.2f–%.2f, q=%.3f).",
      lookup[[sig$feature]], sig$or, sig$low, sig$high, sig$q))
  })
  output$di_expansion_metric <- shiny::renderUI({
    shiny::req(input$di_stage)
    x <- expansion_forest()
    x <- x[x$stage == input$di_stage & x$feature == "z_lowlevel_spectral_centroid_mean", ]
    if (!nrow(x) || !is.finite(x$or[1])) return(NULL)
    ratio <- x$or[1]
    count <- identical(input$di_outcome, "진입곡의 추가 국가 수")
    significant <- is.finite(x$q[1]) && x$q[1] < .05
    shiny::div(class = "d1-audio-result",
      shiny::div(class = "d1-audio-result-label", "International diffusion · Spectral centroid"),
      shiny::div(class = paste("d1-audio-result-value", if (!significant) "d1-audio-result-neutral" else if (ratio < 1) "d1-audio-result-negative" else "d1-audio-result-positive"),
        sprintf("%+.0f%%", 100 * (ratio - 1))),
      shiny::div(class = "d1-audio-result-unit", if (count) "Additional countries among entrants" else "Odds of entering a new country"),
      shiny::div(class = "d1-audio-result-detail",
        if (significant) sprintf("Per 1 SD increase · FDR q=%.3f", x$q[1])
        else "Not statistically significant after FDR correction"))
  })
  output$di_cv <- plotly::renderPlotly({
    cv_sample <- if (!is.null(input$di_cv_sample)) input$di_cv_sample else input$di_sample
    x <- if (identical(cv_sample, "첫 주 1개국 차트 곡")) audio$cv_single else audio$cv
    x$model <- c("A · Background", "B · Background + first week", "C · B + 11 audio features", "D · B + audio PCA")
    p <- plotly::plot_ly()
    p <- plotly::add_trace(p, type = "scatter", mode = "markers+text", x = x$roc_auc, y = x$model, name = "ROC-AUC",
      marker = list(color = audio_green, size = 13),
      text = sprintf("%.3f", x$roc_auc), textposition = "middle right", textfont = list(color = audio_green),
      hovertemplate = "%{y}: %{text}<extra></extra>")
    p <- plotly::add_trace(p, type = "scatter", mode = "markers+text", x = x$pr_auc, y = x$model, name = "PR-AUC",
      marker = list(color = audio_purple, size = 13, symbol = "diamond"),
      text = sprintf("%.3f", x$pr_auc), textposition = "middle right", textfont = list(color = audio_purple),
      hovertemplate = "%{y}: %{text}<extra></extra>")
    audio_layout(plotly::layout(p, title = "Predictive Performance for Entry into a New Country",
      xaxis = list(title = "Artist-grouped 5-fold Cross-validation score", range = c(0, 1)),
      yaxis = list(title = "", autorange = "reversed"),
      legend = list(orientation = "h", x = 0, y = -0.46, yanchor = "top")), 460,
      list(l = 210, r = 45, t = 85, b = 145))
  })
  output$di_cv_result <- shiny::renderUI({
    cv_sample <- if (!is.null(input$di_cv_sample)) input$di_cv_sample else input$di_sample
    limited <- identical(cv_sample, "첫 주 1개국 차트 곡")
    x <- if (limited) audio$cv_single else audio$cv
    ci <- if (limited) audio$summary$single_market_cv_delta_ci else audio$summary$cv_delta_ci
    b <- x[2, ]; named <- x[3, ]; pca <- x[4, ]
    audio_note(sprintf("대표 음향 추가: ROC-AUC %+.3f (95%% 구간 %+.3f~%+.3f), PR-AUC %+.3f. 전체 PCA 추가: ROC-AUC %+.3f (95%% 구간 %+.3f~%+.3f), PR-AUC %+.3f. 같은 곡·분할을 비교했습니다.",
      named$roc_auc - b$roc_auc, ci$representative$low, ci$representative$high,
      named$pr_auc - b$pr_auc, pca$roc_auc - b$roc_auc,
      ci$pca$low, ci$pca$high, pca$pr_auc - b$pr_auc))
  })
}
