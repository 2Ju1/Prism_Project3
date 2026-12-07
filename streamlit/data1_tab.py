"""Data 1 탭: R Shiny의 data1_research.R(+ data1_story.R, data1_audio_module.R, data1_english.R)을 옮긴 것.

EDA(Data Check · Starting Conditions · Research Design) → RQ1 · RQ2 · RQ3 → Audio Features → Research Findings.
모형을 새로 적합하지 않는다. 결과는 data1_research/(두 앱 공통)와 data1_shiny/(build/export_data1_for_streamlit.R)에서 읽는다.
Shiny의 버튼형 '다음' 링크는 Streamlit에서 탭을 바꿀 수 없어 안내 문장으로 둔다.
"""
import json
from html import escape
from pathlib import Path

import numpy as np
import pandas as pd
import plotly.graph_objects as go
import streamlit as st
from plotly.subplots import make_subplots

ROOT = Path(__file__).resolve().parent
RES = ROOT / "data1_research"
SH = ROOT / "data1_shiny"
AUD = SH / "audio"

D1_SPREAD, D1_STAY, D1_GRAY = "#14633F", "#E3A21A", "#A9CDB8"
D1_WEEK_COLORS = ["#A9CDB8", D1_SPREAD]
AUDIO_GREEN, AUDIO_GOLD, AUDIO_LIGHT, AUDIO_CORAL, AUDIO_PURPLE = "#166345", "#E5AA24", "#A8CDBB", "#C47878", "#8C83B8"
MARKET_COLORS = ["#3569A8", "#D17B32", "#35845A", "#A54E5E", "#8067A9", "#3C8D96", "#7F7954", "#78828C"]
AUDIO_FEATURES = {
    "lowlevel.average_loudness": "Average loudness", "rhythm.danceability": "Danceability", "rhythm.bpm": "Tempo (BPM)",
    "lowlevel.spectral_centroid.mean": "Spectral centroid (brightness)", "lowlevel.spectral_entropy.mean": "Spectral entropy",
    "lowlevel.spectral_flux.mean": "Spectral flux", "lowlevel.spectral_rolloff.mean": "Spectral roll-off",
    "lowlevel.zerocrossingrate.mean": "Zero-crossing rate", "rhythm.onset_rate": "Onset rate",
    "tonal.chords_changes_rate": "Chord change rate", "tonal.tuning_diatonic_strength": "Diatonic strength"}
Z_LABEL = {"z_" + k.replace(".", "_"): v for k, v in AUDIO_FEATURES.items()}
MODEL_LABELS = ["No conditions held equal", "+ First-day streams and first market", "+ Artist's previous songs", "+ Label"]
AUC_LABELS = ["① First-week chart days only", "② Day-one conditions only<br>(streams, first market, artist history, label)",
              "③ ② + first-week chart days", "④ ② + new countries entered on days 2–7", "⑤ ④ + first-week chart days"]
DAYS_TITLE = "Days on the first country's chart in week 1 (of 7)"
RQ_NEXT = ["But could this relationship be related to spread that had already started in the first week?",
           "Even if we know day-one conditions and first-week spread, do first-week chart days add predictive information?",
           "Beyond chart behaviour, does the music itself provide information about spread?"]


def fmt_int(x):
    return f"{int(round(x)):,}"


# ---- 자료 -------------------------------------------------------------------------------
@st.cache_resource(show_spinner="Loading Data 1...")  # 읽기만 하므로 복사하지 않고 같은 자료를 씀
def load():
    r = {n: pd.read_csv(RES / f"{n}.csv.gz") for n in ["calendar", "markets", "rank_streams", "early_bins", "definitions"]}
    r["meta"] = json.loads((RES / "metadata.json").read_text(encoding="utf-8"))
    en = json.loads((SH / "data1_en.json").read_text(encoding="utf-8"))
    r["names"], r["copy"] = en["markets"], en["copy"]
    w = json.loads((SH / "firstweek.json").read_text(encoding="utf-8"))
    for k, v in w.items():
        if isinstance(v, dict):
            w[k] = pd.DataFrame(v)
    r["W"] = w
    r["sound"] = pd.read_csv(SH / "sound_map.csv.gz")
    r["audio_counts"] = json.loads((SH / "audio_counts.json").read_text(encoding="utf-8"))
    a = lambda n: pd.read_csv(AUD / n)
    r["audio"] = dict(songs=a("songs_v2.csv.gz"), loadings=a("loadings_v2.csv.gz"), cv=a("cv_results_v2.csv"), cv_single=a("cv_results_single_v2.csv"),
                      forest=a("forest_v2.csv"), forest_single=a("forest_single_v2.csv"), count=a("count_forest_v2.csv"),
                      count_single=a("count_forest_single_v2.csv"), glob=a("global_feature_results_v2.csv"), onset=a("global_onset_effect_v2.csv"),
                      variance=a("variance.csv"))
    v = r["audio"]["variance"]
    r["audio_k"] = int(v.pc[v.cumulative >= 0.9].iloc[0])
    return r


def country(D, code):
    return D["names"].get(str(code).lower(), str(code).upper())


# ---- 모양 -------------------------------------------------------------------------------
CSS = """<style>
.d1r-card h3{font-size:23px;margin-top:0}
.d1r-lead{color:#52685B;margin:0 0 18px;font-size:16px;max-width:760px}
.d1r-flow{display:flex;flex-wrap:wrap;gap:12px;margin:18px 0}.d1r-step{flex:1;min-width:145px;padding:16px 18px;background:#F4F8F5;border-radius:8px}
.d1r-next{margin:22px 0;padding:18px 22px;background:#F4F8F5;color:#14633F}
.d1r-days{display:flex;flex-wrap:wrap;gap:8px;margin:12px 0}.d1r-day{padding:14px;border-radius:4px;background:#EDF0ED}.d1r-day.on{background:#14633F;color:white}
.d1r-facts{display:grid;grid-template-columns:minmax(110px,.35fr) minmax(0,1fr);margin:12px 0 22px;border:1px solid #E5EAE7;border-radius:6px;overflow:hidden}
.d1r-facts dt,.d1r-facts dd{margin:0;padding:12px 14px;border-bottom:1px solid #E5EAE7;font-size:14px;line-height:1.5}.d1r-facts dt{background:#F4F8F5;color:#26312B;font-weight:600}.d1r-facts dd{background:#fff}
.d1r-method-list{padding-left:20px;line-height:1.6}
.d1r-chart-key{display:flex;flex-wrap:wrap;gap:14px 28px;margin:12px 0 4px;line-height:1.6}.d1r-chart-key>span{display:flex;align-items:baseline;gap:10px;color:#52685B;font-size:14px}
.d1r-key-line{display:inline-block;width:26px;border-top:3px solid #14633F}.d1r-key-line.comparison{border-top:3px dashed #E3A21A}
.d1r-msg{display:flex;flex-direction:column;gap:6px;padding:16px 20px;border-left:3px solid #14633F;background:#F4F8F5;margin:16px 0}
.d1r-note{font-size:12px;color:#52685B}.d1r-tag{display:inline-block;font-size:12px;line-height:1.5;background:#F4F8F5;color:#52685B;padding:6px 9px;border-radius:5px;margin:6px 0}
.d1r-start-logic{display:flex;align-items:center;flex-wrap:wrap;gap:10px;margin:14px 0 18px;font-size:13px;color:#52685B}.d1r-start-logic span{padding:10px 14px;background:#F4F8F5;border-radius:5px}
.d1r-story-next{display:flex;flex-direction:column;gap:10px;margin:26px 0;padding:22px;border-left:3px solid #14633F;background:#F4F8F5}.d1r-story-next strong{font-size:17px;color:#26312B}.d1r-story-next span{font-size:13px;color:#52685B}
.d1r-early-summary{display:grid;grid-template-columns:1fr 1fr;gap:14px;margin:18px 0}.d1r-early-card{padding:20px;background:#F4F8F5;border:1px solid #E5EAE7;border-radius:8px}.d1r-early-card h4{font-size:16px;margin:0 0 18px}
.d1r-early-comparison{display:flex;align-items:center;gap:24px}.d1r-early-comparison>div{display:flex;flex-direction:column;gap:7px}.d1r-early-comparison strong{font-size:30px;line-height:1.2;color:#14633F}
.d1r-early-label,.d1r-early-vs,.d1r-early-scope{font-size:12px;color:#52685B}.d1r-early-scope{grid-column:1/-1}
.d1r-rq-timeline{display:grid;grid-template-columns:1fr auto 1.1fr;gap:18px;align-items:center;margin:16px 0 24px}.d1r-rq-phase{padding:22px;background:#F4F8F5;border:1px solid #D8E5DC;border-radius:8px}
.d1r-rq-phase h4{font-size:18px;margin:10px 0 18px}.d1r-rq-phase>span{font-size:12px;color:#52685B;display:block}.d1r-rq-days{display:flex;flex-wrap:wrap;gap:7px;margin:18px 0}
.d1r-rq-days span{padding:10px;background:#E5EAE7;border-radius:4px;font-size:12px}.d1r-rq-days span.on{background:#14633F;color:white}.d1r-rq-value{font-size:19px;color:#14633F;font-weight:700;margin:16px 0}
.d1r-rq-arrow{font-size:28px;color:#14633F}.d1r-rq-markets{font-size:13px;line-height:1.8;margin:14px 0}.d1r-rq-markets strong{display:block;color:#14633F}
.d1r-cohort-purpose{display:flex;flex-direction:column;gap:8px;padding:18px 20px;background:#F4F8F5;border-radius:6px;margin-top:24px}.d1r-cohort-purpose>span{font-size:13px;color:#52685B}.d1r-cohort-purpose>div{display:flex;flex-wrap:wrap;gap:8px 18px;font-size:12px;color:#52685B}
.d1r-cohort-strip{display:flex;flex-wrap:wrap;gap:10px 22px;padding:18px;margin:24px 0;background:#FAFAFA;font-size:12px;color:#52685B}.d1r-cohort-strip strong{color:#26312B}
.d1r-used-vs-context{display:grid;grid-template-columns:1fr 1fr;gap:14px;margin:20px 0}.d1r-used-vs-context>div{padding:16px 18px;background:#F4F8F5;display:flex;flex-direction:column;gap:8px}.d1r-used-vs-context strong{font-size:25px;color:#14633F}.d1r-used-vs-context span{font-size:13px;color:#52685B}
.d1r-research-questions{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:14px;margin:26px 0}.d1r-research-questions>div{display:flex;flex-direction:column;gap:12px;padding:20px;background:#F4F8F5;border-radius:6px}.d1r-research-questions strong{font-size:15px;color:#14633F}.d1r-research-questions span{font-size:13px;color:#52685B}
.d1r-main-question{font-size:17px;line-height:1.6;color:#14633F;margin:6px 0 18px}
.d1r-rq-context{display:flex;flex-wrap:wrap;align-items:baseline;gap:8px 24px;margin:14px 0;padding:16px 20px;background:#F4F8F5;border-radius:6px;font-size:13px;color:#52685B}.d1r-rq-context strong{color:#14633F}
.d1-key{font-size:19px;margin-top:20px;color:#0A3D2A}
.d1-transition{display:flex;align-items:center;gap:30px;margin:40px 0 0;padding:32px 38px;background:#F0F7F2;border-left:4px solid #4C9270;border-radius:8px}.d1-transition h2{margin:0 0 10px;color:#0A3D2A;font-size:26px}
.d1-audio-result{padding:12px 0}.d1-audio-result-label{color:#666;font-size:14px}.d1-audio-result-value{font-size:34px;font-weight:700;margin:16px 0}.d1-audio-result-unit{color:#666;font-size:14px}.d1-audio-result-detail{color:#687B70;font-size:12px;margin-top:12px}
.d1-pos{color:#B68C20}.d1-neg{color:#C47878}.d1-neu{color:#166345}
.d1r-rq-label{font-size:12px;letter-spacing:.06em;color:#52685B;font-weight:700}.d1r-finding-number{font-size:29px;font-weight:700;color:#14633F;line-height:1.25}.d1r-finding-unit{display:block;font-size:12px;color:#52685B;margin:5px 0 14px}
.d1r-results-takeaway{display:flex;flex-wrap:wrap;gap:10px 24px;padding:18px 22px;background:#F4F8F5;border-left:3px solid #14633F;margin-top:22px}.d1r-results-takeaway strong{flex-basis:100%;font-size:18px}.d1r-results-takeaway span{font-size:13px}
.d1r-limit-grid{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:20px}.d1r-limit-card{border:1px solid #E5EAE7;border-radius:8px;padding:22px;background:#fff}
.d1r-limit-heading{display:flex;gap:12px;align-items:baseline;margin-bottom:22px}.d1r-limit-heading h4{font-size:17px;margin:0;padding:0}.d1r-limit-number{font-weight:700;color:#14633F}
.d1r-boundary{display:grid;gap:12px}.d1r-boundary>div{padding:14px;background:#F4F8F5;border-left:3px solid #A9CDB8}.d1r-boundary>div:last-child{background:#FAFAFA;border-left-color:#ADB5BD}.d1r-boundary span{display:block;font-size:10px;letter-spacing:.06em;margin-bottom:5px}
.d1r-limit-card ul{padding-left:18px;margin:18px 0 0}.d1r-limit-card li{font-size:13px;line-height:1.7}
.d1r-sample-strip{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:10px;margin:24px 0}.d1r-sample-strip>div{display:flex;flex-direction:column;gap:8px;padding:12px 8px;background:#F4F8F5;border-radius:5px}.d1r-sample-strip strong{font-size:22px;color:#14633F}.d1r-sample-strip span{font-size:12px}
.d1r-limit-emphasis{padding-top:16px;margin-top:16px;border-top:1px solid #E5EAE7;font-size:13px;font-weight:600}
.d1r-association{display:flex;align-items:center;gap:12px;padding:16px;background:#F4F8F5;text-align:center}.d1r-association span{flex:1;font-size:14px}.d1r-association strong{font-size:25px;color:#14633F}
.d1r-folds{display:flex;flex-wrap:wrap;gap:7px;margin:16px 0 24px}.d1r-folds span{padding:9px 10px;background:#F4F8F5;border:1px solid #A9CDB8;border-radius:4px;font-size:12px}
.d1r-future-boundary{display:flex;flex-direction:column;gap:6px;padding:14px;border:1px dashed #ADB5BD;font-size:13px}
.d1r-bridge-heading{margin:32px 0 24px;padding-top:26px;border-top:1px solid #E5EAE7}.d1r-bridge-heading>span,.d1r-kicker{font-size:11px;letter-spacing:.07em;font-weight:700;color:#52685B}.d1r-bridge-heading h4{font-size:22px;margin:10px 0}
.d1r-bridge-grid{display:grid;grid-template-columns:1fr .8fr 1fr;gap:20px}.d1r-bridge-node{padding:24px 22px;background:#F4F8F5;border:1px solid #D8E5DC;border-radius:8px}.d1r-bridge-node h4{font-size:19px;margin:12px 0;padding:0}
.d1r-bridge-unit{font-size:12px;color:#52685B}.d1r-bridge-node li{font-size:14px;line-height:1.7}.d1r-bridge-destination{border-top:3px solid #14633F}
.d1r-bridge-gap{display:flex;flex-direction:column;justify-content:center;align-items:center;gap:16px;padding:20px 6px;text-align:center;font-size:13px;color:#52685B}.d1r-bridge-gap strong{font-size:18px;color:#14633F}.d1r-bridge-arrow{font-size:32px;color:#14633F}
@media(max-width:760px){.d1r-limit-grid,.d1r-bridge-grid,.d1r-research-questions,.d1r-rq-timeline,.d1r-used-vs-context,.d1r-early-summary{grid-template-columns:1fr}}
</style>"""


def html(s):
    st.markdown(s, unsafe_allow_html=True)


def facts(**kw):
    return "<dl class='d1r-facts'>" + "".join(f"<dt>{escape(k.replace('_', ' '))}</dt><dd>{v}</dd>" for k, v in kw.items()) + "</dl>"


def facts_list(items):
    return "<dl class='d1r-facts'>" + "".join(f"<dt>{escape(k)}</dt><dd>{escape(str(v))}</dd>" for k, v in items) + "</dl>"


def flow(*steps):
    return "<div class='d1r-flow'>" + "".join(f"<div class='d1r-step'>{escape(s)}</div>" for s in steps) + "</div>"


def key(text):
    html(f"<p class='d1-key'>{escape(text)}</p>")


def note(text):
    st.caption(text)


def next_q(text):
    html(f"<div class='d1r-next'><strong>Next question · </strong>{escape(text)}</div>")


def layout(fig, title="", y="", height=420):
    fig.update_layout(title=dict(text=title), paper_bgcolor="white", plot_bgcolor="white", font=dict(color="#26312B"), height=height,
                      margin=dict(t=65, b=85, l=65, r=30), legend=dict(orientation="h", y=-0.2))
    fig.update_yaxes(title=y, gridcolor="#E5EAE7")
    return fig


def show(fig, k):
    st.plotly_chart(fig, width="stretch", key=k, config={"displaylogo": False})


# ---- 그림 (Shiny와 같은 모양) ---------------------------------------------------------------
def columns_fig(labels, values, text, colors, title, xtitle, ytitle, height):
    fig = go.Figure(go.Bar(x=labels, y=values, marker_color=colors, text=text, textposition="outside", cliponaxis=False,
                           hovertext=[f"{l}<br>{t}" for l, t in zip(labels, text)], hoverinfo="text"))
    fig.update_layout(title=title, height=height, margin=dict(t=60), xaxis_title=xtitle, yaxis=dict(title=ytitle, range=[0, 1.2 * max(values)]), showlegend=False)
    return fig


def range_fig(labels, est, lo, hi, fmt, title, xtitle, height, hover="Difference"):
    est, lo, hi = map(np.asarray, (est, lo, hi))
    span = max(hi) - min(0, min(lo))
    f = lambda v: format(v, fmt)
    fig = go.Figure(go.Scatter(y=labels, x=est, mode="markers+text", marker=dict(size=13, color=D1_SPREAD),
                               error_x=dict(type="data", symmetric=False, array=hi - est, arrayminus=est - lo, color="#A9CDB8", thickness=3),
                               text=[f(v) for v in est], textposition="top center", cliponaxis=False, hoverinfo="text",
                               hovertext=[f"{l}<br>{hover} {f(e)} (range {f(a)} to {f(b)})" if hover == "Difference" else
                                          f"{l}<br>Estimate {e:+.3f}<br>95% CI {a:+.3f} to {b:+.3f}" for l, e, a, b in zip(labels, est, lo, hi)]))
    fig.update_layout(title=title, height=height, margin=dict(t=60, l=10), showlegend=False,
                      xaxis=dict(title=xtitle, range=[min(0, min(lo)) - 0.12 * span, max(hi) + 0.12 * span], zeroline=False),
                      yaxis=dict(title="", automargin=True, categoryorder="array", categoryarray=list(reversed(labels))),
                      shapes=[dict(type="line", x0=0, x1=0, yref="paper", y0=0, y1=1, line=dict(dash="dot", color="#888"))])
    return fig


def score_bars(labels, scores, colors, title, height):
    scores = np.asarray(scores)
    fig = go.Figure(go.Bar(y=labels, x=100 * scores - 50, base=50, orientation="h", marker_color=colors, text=[f"{s:.3f}" for s in scores],
                           textposition="outside", cliponaxis=False, hovertext=[f"{l}<br>ROC-AUC {s:.3f}" for l, s in zip(labels, scores)], hoverinfo="text"))
    fig.update_layout(title=title, height=height, margin=dict(t=90, l=10), showlegend=False,
                      xaxis=dict(title="Score (0.5 = no relationship)", range=[50, 100], tickvals=[50, 60, 70, 80, 90, 100],
                                 ticktext=["0.5", "0.6", "0.7", "0.8", "0.9", "1.0"]),
                      yaxis=dict(title="", automargin=True, categoryorder="array", categoryarray=list(reversed(labels))))
    return fig


def audio_layout(fig, height=360, margin=None):
    fig.update_layout(paper_bgcolor="white", plot_bgcolor="white", font=dict(family="Arial", color="#0D3D2D"), height=height,
                      margin=margin or dict(l=120, r=45, t=115, b=95))
    return fig


def audio_relation(q, value, baseline):
    return np.where(pd.notna(q) & (q < 0.05), np.where(value < baseline, "Significant negative association", "Significant positive association"),
                    "Not statistically significant")


def audio_forest(x, value, low, high, baseline, size):
    x = x.copy(); x["relation"] = audio_relation(x.q, x[value], baseline)
    levels = ["Significant positive association", "Significant negative association", "Not statistically significant"]
    colors = [AUDIO_GOLD, AUDIO_CORAL, AUDIO_GREEN]
    fig = go.Figure()
    for lev, col in zip(levels, colors):
        y = x[x.relation == lev]
        if not len(y):
            fig.add_scatter(x=[baseline], y=[x.label.iloc[0]], mode="markers", visible="legendonly", name=lev, marker=dict(size=size, color=col), hoverinfo="skip")
        else:
            fig.add_scatter(x=y[value], y=y.label, mode="markers", name=lev, marker=dict(size=size, color=col),
                            error_x=dict(type="data", symmetric=False, color=col, thickness=1.5, array=y[high] - y[value], arrayminus=y[value] - y[low]),
                            text=[f"{l}<br>Ratio/change {v:.2f}<br>95% CI {a:.2f}–{b:.2f}<br>q={q:.3f}" for l, v, a, b, q in zip(y.label, y[value], y[low], y[high], y.q)],
                            hovertemplate="%{text}<extra></extra>")
    fig.update_layout(legend=dict(orientation="h", y=1.05, x=0), yaxis=dict(categoryorder="array", categoryarray=list(x.label)))
    return fig


# ---- EDA --------------------------------------------------------------------------------
def calendar_fig(D, countries, dates):
    x = D["calendar"]
    x = x[x.country.isin(countries) & (x.date >= str(dates[0])) & (x.date <= str(dates[1]))]
    cc = [c for c in countries if c in set(x.country)]
    if not cc:
        return None, x
    fig = make_subplots(rows=len(cc), cols=1, shared_xaxes=True, vertical_spacing=0.05)
    for i, c in enumerate(cc, 1):
        z = x[x.country == c].sort_values("date")
        obs = z.chart_observed.astype(bool).to_numpy()
        fig.add_scatter(x=pd.to_datetime(z.date), y=np.where(obs, z["rows"], np.nan), mode="lines", line=dict(color="#3569A8", width=2),
                        connectgaps=False, showlegend=False, name=country(D, c), row=i, col=1)
        d = pd.to_datetime(z.date).to_numpy()
        missing = ~obs
        brk = np.r_[True, (missing[1:] != missing[:-1]) | (np.diff(d).astype("timedelta64[D]").astype(int) != 1)]
        g = np.cumsum(brk)
        for gid in np.unique(g[missing]):
            idx = np.flatnonzero((g == gid) & missing)
            fig.add_vrect(x0=z.date.iloc[idx[0]], x1=str((pd.Timestamp(z.date.iloc[idx[-1]]) + pd.Timedelta(days=1)).date()),
                          fillcolor="#D5D9DE", opacity=0.65, line_width=0, layer="below", row=i, col=1)
        fig.add_hline(y=200, line_dash="dot", line_color="#9AA4AA", row=i, col=1)
    fig.update_xaxes(type="date", dtick="M6", tickformat="%Y-%m")
    layout(fig, "Daily chart entries", height=max(320, 115 * len(countries)))
    for i, c in enumerate(cc, 1):
        fig.update_yaxes(range=[0, 210], title=country(D, c), row=i, col=1)
    return fig, x


def market_fig(D, markets, metric):
    x = D["rank_streams"]; x = x[x.country.isin(markets)]
    fig = go.Figure()
    for i, c in enumerate(dict.fromkeys(x.country)):
        z = x[x.country == c].sort_values("rank")
        fig.add_scatter(x=z["rank"], y=z[metric], mode="lines", name=country(D, c), line=dict(color=MARKET_COLORS[i]))
    ylabel = "Share of chart streams" if metric == "mean_share" else "Streams"
    layout(fig, "", ylabel)
    fig.update_layout(showlegend=False, margin=dict(t=30, b=100, l=90, r=30), font=dict(size=13),
                      xaxis=dict(automargin=True, title=dict(text="Original chart rank", standoff=28)),
                      yaxis=dict(automargin=True, title=dict(text=ylabel, standoff=24)))
    return fig


def market_legend(D, markets):
    x = D["rank_streams"]; cc = list(dict.fromkeys(x[x.country.isin(markets)].country))
    return "<div class='d1r-chart-key'>" + "".join(
        f"<span><span class='d1r-key-line' style='border-color:{MARKET_COLORS[i]}'></span>{escape(country(D, c))}</span>" for i, c in enumerate(cc)) + "</div>"


def early_fig(x, k, height):
    col = "mean_future_days" if k == "days" else "mean_future_markets"
    label = "Later unique active days" if k == "days" else "Later new countries"
    fig = go.Figure(go.Scatter(x=x.popularity_bin, y=x[col], mode="lines+markers", line=dict(color="#14633F"), text=[f"Tracks: {n}" for n in x.n],
                               hoverinfo="x+y+text"))
    layout(fig, label, label, height)
    fig.update_layout(xaxis_title="Relative-rank bin: Closer to 0 means a higher rank")
    return fig


def early_cards(x, window):
    best = x.loc[x.popularity_bin.idxmin()]; weak = x.loc[x.popularity_bin.idxmax()]; peak = x.loc[x.mean_future_markets.idxmax()]
    return (f"<div class='d1r-early-summary'><div class='d1r-early-card'><h4>Later chart activity</h4><div class='d1r-early-comparison'>"
            f"<div><span class='d1r-early-label'>Highest-rank bin</span><strong>{best.mean_future_days:.1f}</strong></div><span class='d1r-early-vs'>vs</span>"
            f"<div><span class='d1r-early-label'>Lowest-rank bin</span><strong>{weak.mean_future_days:.1f}</strong></div></div>"
            f"<span class='d1r-note'>Mean later active days</span></div>"
            f"<div class='d1r-early-card'><h4>Later country entry</h4><div class='d1r-early-comparison'><div><span class='d1r-early-label'>"
            f"Peak at relative-rank bin {peak.popularity_bin:.1f}</span><strong>{peak.mean_future_markets:.2f}</strong></div></div>"
            f"<span class='d1r-note'>Mean new countries: Peak bin differs from highest-rank bin</span></div>"
            f"<div class='d1r-early-scope'>{'Day-one' if window == 1 else 'First-week'} inputs → Days {'2' if window == 1 else '8'}–90 outcomes: Descriptive bin averages</div></div>")


def set_countries(v):
    st.session_state["d1r_countries"] = v


def render_eda(D):
    W = D["W"]
    t_check, t_start, t_design = st.tabs(["Data Check", "Starting Conditions", "Research Design"])
    with t_check, st.container(border=True):
        html("<h3>1. Check the records before counting chart days</h3><p class='d1r-lead'>An unobserved chart day is unknown, not evidence that a track left the chart.</p>")
        choices = sorted(D["calendar"].country.unique(), key=lambda c: country(D, c))
        st.session_state.setdefault("d1r_countries", ["us", "gb", "jp", "vn"])
        with st.container(border=True):
            c1, c2 = st.columns([7, 5])
            cs = c1.multiselect("Markets to display: Up to 8", choices, format_func=lambda c: country(D, c), max_selections=8, key="d1r_countries")
            dates = c2.date_input("Observation period", (pd.Timestamp("2017-01-01"), pd.Timestamp("2018-12-31")),
                                  min_value=pd.Timestamp("2017-01-01"), max_value=pd.Timestamp("2018-12-31"), key="d1r_dates")
            b1, b2, _ = st.columns([1, 1.4, 4])
            b1.button("Clear selection", on_click=set_countries, args=([],), key="d1r_clear")
            b2.button("Restore default markets", on_click=set_countries, args=(["us", "gb", "jp", "vn"],), key="d1r_reset")
        ok = len(dates) == 2 and dates[0] <= dates[1]
        fig, sub = calendar_fig(D, cs, dates) if ok else (None, D["calendar"].iloc[:0])
        if fig is None:
            st.warning("Select at least one market and a valid date range.")
        else:
            show(fig, "d1r_calendar")
        html("<div class='d1r-msg'><strong>Observed absence ≠ missing observation</strong><span>Blue: recorded chart entries; grey: unobserved days.</span></div>")
        with st.expander("Coverage & data details"):
            html(facts(Selected_sample=f"Selected markets: {sub.country.nunique()}; market–days: {fmt_int(len(sub))}; observed market–days: {fmt_int(sub.chart_observed.astype(bool).sum())}",
                       Filters="Market and date controls affect this chart only", Missing_days="Unknown; not zero; lines stop at gaps"))
            html(flow("Chart observed + track present → Active day", "Chart observed + track absent → Inactive day", "Chart unobserved → Unknown (not zero)"))
            st.markdown("#### Measure definitions in the full observed data")
            z = D["definitions"].copy()
            z["definition"] = ["Unique active days per track", "Calendar span from first to last appearance", "Longest consecutive spell in one market",
                               "Active days per track–market pair", "Market-days summed across countries"]
            z.columns = ["Definition", "Records", "Minimum", "Median", "P90", "Maximum"]
            st.dataframe(z, hide_index=True, width="stretch")
            html("<span class='d1r-tag'>Full observed data; different from the RQ new-release cohort</span>")
        st.caption("Next: consider the starting conditions →")

    with t_start, st.container(border=True):
        html("<h3>2. Consider differences at the starting point</h3><p class='d1r-lead'>Streaming scale differs by market. The RQ models consider starting conditions alongside persistence.</p>")
        st.markdown("#### Comparison of selected markets")
        choices = sorted(D["calendar"].country.unique(), key=lambda c: country(D, c))
        mk = st.multiselect("Markets to compare", choices, ["us", "gb", "br", "jp"], format_func=lambda c: country(D, c), max_selections=8, key="d1r_market")
        html("<span class='d1r-note'>Average streams by original chart rank, 2017–2018. Selected markets only; market context, not a day-one model result.</span>")
        if mk:
            html(market_legend(D, mk)); show(market_fig(D, mk, "mean_streams"), "d1r_market_plot")
        else:
            st.warning("Select at least one market to compare.")
        st.markdown("#### Conditions considered in RQ1–3")
        html("<div class='d1r-start-logic'><span>Day-one streams</span><span>Initial market</span><span>Artist history</span><span>Label</span></div>"
             "<span class='d1r-note'>The market comparison illustrates scale differences; it does not test every model control.</span>")
        with st.expander("Method & market summary"):
            html(facts(Period="2017–2018", Main_chart="Mean streams at each original rank, by market",
                       Filter_scope="Selected markets affect both market comparison plots; no date filter",
                       Model_use="log(first-day streams) + initial-market fixed effects; artist history and label enter later adjustments"))
            z = D["markets"]; z = z[z.country.isin(mk)]
            st.dataframe(pd.DataFrame({"Market": [country(D, c) for c in z.country], "Tracks": z.unique_tracks, "Observed_days": z.observed_days,
                                       "Min_daily_entries": z.min_daily_rows, "Max_daily_entries": z.max_daily_rows}), hide_index=True, width="stretch")
        with st.expander("Additional exploration: chart-share normalisation"):
            html("<span class='d1r-tag'>Context only: this normalised measure is not used in the RQ models.</span>")
            if mk:
                html(market_legend(D, mk)); show(market_fig(D, mk, "mean_share"), "d1r_market_share_plot")
        with st.expander("Additional exploration: early popularity patterns"):
            st.markdown("#### First-week popularity and days 8–90 outcomes")
            html("<span class='d1r-tag'>34,008-track descriptive cohort; popularity is not the first-market persistence input.</span>")
            eb = D["early_bins"]
            early = eb[eb.observation_days == 7].sort_values("popularity_bin"); dayone = eb[eb.observation_days == 1].sort_values("popularity_bin")
            a, b = st.columns(2)
            with a: show(early_fig(early, "days", 360), "d1r_pop_days")
            with b: show(early_fig(early, "markets", 360), "d1r_pop_markets")
            html(early_cards(early, 7))
            if st.toggle("Optional background: day-one popularity", key="d1r_dayone_toggle"):
                html("<span class='d1r-tag'>Day-one inputs; days 2–90 outcomes. Different windows are not prediction-score comparisons.</span>")
                a, b = st.columns(2)
                with a: show(early_fig(dayone, "days", 340), "d1r_dayone_days")
                with b: show(early_fig(dayone, "markets", 340), "d1r_dayone_markets")
                html(early_cards(dayone, 1))
            html(facts(Sample=f"Common 90-day EDA cohort: {fmt_int(early.n.sum())} tracks: Means within early relative-rank bins",
                       Rank_scale="Closer to 0 means a higher rank", Interpretation="Descriptive means; separate from adjusted new-release RQ analyses"))
        html("<div class='d1r-story-next'><strong>Does persistence add information beyond starting conditions?</strong><span>Next: define the research design →</span></div>")

    with t_design, st.container(border=True):
        html("<h3>3. Separate first-week information from later outcomes</h3><p class='d1r-lead'>Measure days in the first market on days 1–7, then examine additional country entry on days 8–90.</p>")
        days = "".join(f"<span class='{'on' if d in (1, 2, 4, 7) else ''}'>Day {d}</span>" for d in range(1, 8))
        html("<span class='d1r-tag'>Illustrative example, not an actual track</span><div class='d1r-rq-timeline'>"
             "<div class='d1r-rq-phase'><span>DAYS 1–7: INPUT</span><h4>Days in the first market</h4><span>First market: United States</span>"
             f"<div class='d1r-rq-days'>{days}</div><div class='d1r-rq-value'>X = 4 active days</div><span>Present on days 1, 2, 4 and 7; cumulative, not consecutive</span></div>"
             "<span class='d1r-rq-arrow'>→</span><div class='d1r-rq-phase'><span>DAYS 8–90: OUTCOMES</span><h4>Additional countries</h4>"
             "<div class='d1r-rq-markets'>Already entered by day 7:<strong>United States, Canada</strong></div>"
             "<div class='d1r-rq-markets'>First entered on days 8–90:<strong>United Kingdom, Germany</strong></div>"
             "<div class='d1r-rq-value'>Count = 2; any new entry = Yes</div><span>Countries entered by day 7 are excluded</span></div></div>")
        e = W["early"]
        html("<div class='d1r-cohort-purpose'><strong>Why new releases?</strong><span>Focus on early chart response near release.</span>"
             "<div><span>2017–2018 releases</span><span>First chart entry: −1 to +30 days from release</span></div></div>"
             f"<div class='d1r-cohort-strip'><strong>{fmt_int(W['n'])} new releases</strong><span>{fmt_int(W['n_same'])} tracks in adjusted / prediction comparisons</span>"
             "<span>Separate from the 34,008-track descriptive EDA cohort</span></div>"
             "<div><h4>Why consider first-week diffusion separately?</h4><div class='d1r-used-vs-context'>"
             f"<div><strong>{fmt_int(e.n.iloc[1])}</strong><span>Entered another country on days 2–7</span></div>"
             f"<div><strong>{fmt_int(e.n.iloc[0])}</strong><span>No new-country entry on days 2–7</span></div></div>"
             "<span class='d1r-note'>Full new-release cohort. RQ2 repeats the adjusted analysis without first-week diffusers.</span></div>"
             "<div class='d1r-research-questions'><div><strong>RQ1: Association</strong><span>Does the association remain after adjustment?</span></div>"
             "<div><strong>RQ2: Early diffusion</strong><span>What changes without first-week diffusers?</span></div>"
             "<div><strong>RQ3: Prediction</strong><span>Does persistence add predictive information?</span></div></div>")
        with st.expander("Method & variable definitions"):
            html(facts_list([("RQ input X", "Days appearing in the first country during days 1–7; range 1–7"),
                             ("Count outcome", "Countries first entered on days 8–90; excludes all countries entered by day 7"),
                             ("Binary outcome", "Whether at least one new country was entered on days 8–90"),
                             ("Illustration", "A fictional timeline for explaining definitions, not an actual track"),
                             ("New-release entry period", " to ".join(W["period"]))]))
            st.markdown("#### Illustrative example: One track in one market")
            html("<div class='d1r-days'>" + "".join(f"<div class='d1r-day {'on' if d in (1, 2, 4, 5) else 'off'}'>Day {d}<br>{'Present' if d in (1, 2, 4, 5) else 'Absent'}</div>"
                                                    for d in range(1, 8)) + "</div>")
            html(facts_list([("Cumulative days", "4: Days 1, 2, 4 and 5"), ("Longest spell", "2 consecutive days"), ("Re-entry", "Day 4"),
                             ("Counting unit", "Active in any country ≠ active in one specific market")]))
            html(flow("M1: Countries entered on day 1", "M90: All countries entered by day 90", "After day 1: M90 − M1", "Days 8–90: M90 − M7"))
            html("<ul class='d1r-method-list'><li>M7 = markets entered during the first seven days.</li><li>New markets = set difference: Global excluded.</li></ul>")
        st.caption("Continue to RQ1–3 →")


# ---- RQ1–3 ------------------------------------------------------------------------------
def render_rq(D):
    W = D["W"]; g = W["groups"]; m4 = W["models"].iloc[3]; q = W["quiet_fit"].iloc[0]; au = W["auc"]
    html(f"<div class='d1r-rq-context'><strong>First-market days 1–7 → New-country entry on days 8–90</strong><span>{fmt_int(W['n_same'])} tracks in adjusted / prediction comparisons</span></div>")
    with st.expander("Design & sample reference"):
        html(facts_list([("Input", "Days appearing in the first market during days 1–7"), ("Outcomes", "Count of, or any, additional country entries on days 8–90"),
                         ("New releases", fmt_int(W["n"])), ("Adjusted / prediction sample", fmt_int(W["n_same"])),
                         ("No first-week diffusion: adjusted sample", fmt_int(W["n_quiet"])),
                         ("Prediction positives", f"{fmt_int(W['events'])} ({100 * W['events'] / W['n_auc']:.2f}%)")]))
    t1, t2, t3 = st.tabs(["RQ1 · Association", "RQ2 · Early spread", "RQ3 · Predictive information"])
    with t1:
        st.markdown("## RQ 1 · Do songs that stay longer on their first country's chart in the first week also reach more other countries?")
        st.markdown("### Songs that stayed 1–3 days vs 4–7 days on their first country's chart in the first week")
        show(columns_fig(["1–3 days", "4–7 days"], g["mean"], [f"{m:.2f} countries ({fmt_int(n)} songs)" for m, n in zip(g["mean"], g.n)], D1_WEEK_COLORS,
                         "New countries entered on days 8–90 (average)", DAYS_TITLE, "Number of countries", 400), "d1w_group_mean")
        key(f"Average new countries: {g['mean'].iloc[0]:.2f} → {g['mean'].iloc[1]:.2f}")
        note(f"{fmt_int(W['n'])} new releases")
        st.markdown("### Could it be because they started under different conditions?")
        z = W["models"]
        show(range_fig(MODEL_LABELS, z.est, z.lo, z.hi, "+.3f", "Difference in new countries per extra day in the first week",
                       "Difference in new countries on days 8–90", 380), "d1w_models")
        key(f"Even among similar songs the difference remains: {z.est.iloc[0]:+.3f} → {m4.est:+.3f} countries per day")
        st.write(f"Share entering a new country later: 1–3 days in week 1 {100 * g.any_new.iloc[0]:.2f}% / 4–7 days {100 * g.any_new.iloc[1]:.2f}%")
        next_q(RQ_NEXT[0])
    with t2:
        st.markdown("## RQ 2 · What changes when first-week diffusers are excluded?")
        st.write("We estimate the adjusted association separately among tracks with no new-country entry on days 2–7.")
        e = W["early"]
        a, b = st.columns([5, 7])
        with a:
            show(columns_fig(["Had not spread", "Already spread"], 100 * e.any_new, [f"{100 * v:.1f}% (of {fmt_int(n)} songs)" for v, n in zip(e.any_new, e.n)],
                             [D1_GRAY, D1_SPREAD], "Songs that entered a new country on days 8–90", "Entered another country on days 2–7", "Share of songs (%)", 380), "d1w_early")
        with b:
            show(range_fig([f"All ({fmt_int(W['n_same'])} songs)", f"Not spread on days 2–7 ({fmt_int(W['n_quiet'])} songs)"],
                           [m4.est, q.est], [m4.lo, q.lo], [m4.hi, q.hi], "+.3f", "Difference per extra day (all conditions held equal)",
                           "Difference in new countries", 380), "d1w_quiet")
        key(f"Adjusted estimates: {m4.est:+.3f} overall versus {q.est:+.3f} without first-week diffusion")
        st.write(f"Descriptive new-release cohort: {fmt_int(e.n.iloc[1])} tracks ({100 * e.n.iloc[1] / e.n.sum():.0f}%) had first-week diffusion. "
                 f"Later entry occurred in {100 * e.any_new.iloc[1]:.0f}% of these tracks versus {100 * e.any_new.iloc[0]:.1f}% of the other tracks.")
        note("Separate populations: a smaller association does not establish why tracks spread or measure a causal mediation percentage.")
        next_q(RQ_NEXT[1])
    with t3:
        st.markdown("## RQ 3 · If we know these conditions, do first-week chart days help prediction?")
        a, b = st.columns([7, 5])
        with a:
            show(score_bars(AUC_LABELS, au.auc, [D1_GRAY, D1_GRAY, D1_SPREAD, D1_GRAY, D1_SPREAD],
                            f"How well can we pick the songs that<br>reach a new country? ({fmt_int(W['n_auc'])} new releases)", 400), "d1w_auc")
        with b:
            z = W["gain"]
            show(range_fig(["Added to day-one conditions", "When early spread is also known"], 100 * z["diff"], 100 * z.lo, 100 * z.hi, "+.1f",
                           "How much does the score rise when first-week chart days are added?", "Score increase (pp)", 400), "d1w_gain")
        key(f"ROC-AUC {au.auc.iloc[1]:.3f} → {au.auc.iloc[2]:.3f}; once spread on days 2–7 is also known, {au.auc.iloc[3]:.3f} → {au.auc.iloc[4]:.3f}")
        st.markdown("## Overall: staying longer on the chart is not enough to explain spread")
        st.write("Saying that a song reaches other countries just because it stayed longer on the chart is an overreach.")
        st.markdown(f"- The separate subgroup without first-week diffusion has a smaller estimated association ({m4.est:+.3f} versus {q.est:+.3f} countries per extra day).\n"
                    f"- First-week chart days alone barely rank the songs that spread (score {au.auc.iloc[0]:.3f}), while day-one conditions do much better ({au.auc.iloc[1]:.3f}).\n"
                    "- The subgroup comparison does not identify a causal effect. Adding persistence provides a modest cross-validated prediction gain.")
        next_q(RQ_NEXT[2])


# ---- 음향 --------------------------------------------------------------------------------
def audio_family(f):
    if f.startswith("rhythm."): return "Rhythm"
    if f.startswith("tonal."): return "Harmony and tonality"
    if "melbands" in f: return "Mel frequency bands"
    if "barkbands" in f: return "Bark frequency bands"
    if "erbbands" in f: return "ERB frequency bands"
    if f.startswith("lowlevel.spectral_"): return "Spectral features"
    return "Other audio features"


def render_audio(D):
    A = D["audio"]; ak = D["audio_k"]; audio_pc = [f"PC{i}" for i in range(1, ak + 1)]
    st.markdown("## Beyond Popularity: Does the Music Itself Matter?")
    st.write("Do audio features provide information about international diffusion beyond chart behaviour?")

    st.markdown("## 1. Do songs that spread internationally have distinct audio features?")
    st.markdown("### ① PCA and Interpretation")
    key(f"{fmt_int(len(A['songs']))} songs analysed · {fmt_int(D['audio_counts']['raw_features'])} PCA input features")
    v = A["variance"]
    fig = go.Figure(go.Scatter(x=v.pc, y=v.cumulative * 100, mode="lines", line=dict(color=AUDIO_GREEN, width=3), hovertemplate="%{x} PCs · cumulative %{y:.1f}%<extra></extra>"))
    fig.update_layout(title="Cumulative Explained Variance of Audio Features",
                      xaxis=dict(title="Number of principal components", tickvals=sorted({1, ak, *range(200, int(v.pc.max()) + 1, 200)}), range=[0, v.pc.max()]),
                      yaxis=dict(title="Cumulative explained variance (%)", range=[0, 102]),
                      shapes=[dict(type="line", x0=0, x1=v.pc.max(), y0=90, y1=90, line=dict(color=AUDIO_GOLD, dash="dash")),
                              dict(type="line", x0=ak, x1=ak, y0=0, y1=90, line=dict(color="#0D3D2D", dash="dot"))],
                      annotations=[dict(x=ak, y=90, text=f"{ak} PCs · {100 * v.cumulative.iloc[ak - 1]:.1f}%", showarrow=True, ax=65, ay=22)])
    show(audio_layout(fig, 390), "di_variance")
    pc = st.selectbox("Select a principal component", audio_pc, key="di_pc")
    x = pd.DataFrame({"feature": A["loadings"].feature, "value": A["loadings"][pc]})
    x["family"] = x.feature.map(audio_family); x["contribution"] = 100 * x.value ** 2 / (x.value ** 2).sum()
    gfam = x.groupby("family").agg(contribution=("contribution", "sum"), n=("feature", "size")).reset_index()
    gfam["input_share"] = 100 * gfam.n / len(x); gfam = gfam.sort_values("contribution", ascending=False)
    fig = go.Figure()
    fig.add_bar(x=gfam.input_share, y=gfam.family, orientation="h", name="Share of input features", marker_color=AUDIO_LIGHT,
                text=[f"{s:.1f}%" for s in gfam.input_share], textposition="outside", textfont=dict(size=12),
                hovertemplate="%{y}<br>Share of input features %{x:.1f}%<extra></extra>")
    fig.add_bar(x=gfam.contribution, y=gfam.family, orientation="h", name=f"Share of {pc} squared loadings", marker_color=AUDIO_GREEN,
                text=[f"{s:.1f}%" for s in gfam.contribution], textposition="outside", textfont=dict(size=12),
                hovertemplate="%{y}<br>Squared Loadings %{x:.1f}%<extra></extra>")
    fig.update_layout(title=f"Audio Feature Contributions to {pc}", barmode="group", legend=dict(orientation="h", y=-0.48, x=0, yanchor="top"),
                      xaxis=dict(title="Share (%)", range=[0, max(gfam.contribution.max(), gfam.input_share.max()) * 1.3]),
                      yaxis=dict(title="", categoryorder="array", categoryarray=list(gfam.family[::-1])))
    show(audio_layout(fig, 480, dict(l=195, r=45, t=85, b=145)), "di_loading_family")
    note("Frequency bands are measured separately, so frequency-related features are numerous. When the dark bar is proportionally longer than the light bar, "
         "that feature category contributes more to the selected PC than its feature count would suggest.")
    st.markdown("### ② Comparing Diffused and Non-diffused Songs")
    c1, c2, c3 = st.columns(3)
    pcs5 = [f"PC{i}" for i in range(1, 6)]
    ax_x = c1.selectbox("X-axis", pcs5, 0, key="d1_ax_x"); ax_y = c2.selectbox("Y-axis", pcs5, 1, key="d1_ax_y")
    single = c3.checkbox("Songs charting in only one country during the first week", False, key="d1_audio_single")
    a = D["sound"]; a = a[a.one_country.astype(str).str.upper() == "TRUE"] if single else a
    fig = go.Figure()
    for grp, name, col, op in [(0, "Non-diffused songs", D1_GRAY, 0.45), (1, "Diffused songs", D1_SPREAD, 0.9)]:
        d = a[a.expanded == grp]
        fig.add_scattergl(x=d[ax_x], y=d[ax_y], mode="markers", name=f"{name} ({fmt_int(len(d))})", hoverinfo="text",
                          marker=dict(size=7, color=col, opacity=op, line=dict(color="white", width=0.5)),
                          text=[f"{t} · {ar}<br>New countries on days 8–90: {n}" for t, ar, n in zip(d.title, d.artist, d.new_after)])
    span = lambda s: (lambda q: [q[0] - 0.08 * (q[1] - q[0]), q[1] + 0.08 * (q[1] - q[0])])(np.quantile(s, [0.005, 0.995]))
    fig.update_layout(title="PCA Map of Audio Features", height=500, margin=dict(t=50, b=100), legend=dict(orientation="h", y=-0.2, x=0),
                      xaxis=dict(title=ax_x, zeroline=False, range=span(a[ax_x])), yaxis=dict(title=ax_y, zeroline=False, range=span(a[ax_y])))
    show(fig, "d1_sound_map")
    note("A diffused song entered at least one additional country chart on days 8–90.")
    key("In the visualised principal-component space, diffused and non-diffused songs are not clearly separated.")
    note("We next examine individual audio features.")

    st.markdown("## 2. Which audio features are associated with popularity and international diffusion?")
    st.markdown("### ① Audio Features and Global Popularity")
    c1, c2 = st.columns([4, 1])
    x = A["glob"].copy(); x["label"] = x.feature.map(AUDIO_FEATURES); x = x.sort_values("percent")
    fig = audio_forest(x, "percent", "low_percent", "high_percent", 0, 12)
    fig.update_layout(title="Audio Features Associated with Global Chart Performance",
                      xaxis=dict(title="Change in Global chart streams (%) per 1 SD increase", zeroline=True, zerolinecolor="#888"), yaxis_title="")
    with c1: show(audio_layout(fig, 540), "di_global_forest")
    c2.markdown("<div class='d1-audio-result'><div class='d1-audio-result-label'>Global popularity<br>Onset rate</div><div class='d1-audio-result-value d1-pos'>+41%</div>"
                "<div class='d1-audio-result-unit'>90-day Global chart streams</div><div class='d1-audio-result-detail'>Per 1 SD increase · FDR q=0.028</div></div>",
                unsafe_allow_html=True)
    note("Eleven representative audio features with 95% confidence intervals. A one-standard-deviation higher Onset rate was associated with approximately 41% "
         "higher 90-day Global chart streams (FDR q=0.028). Onset rate measures how often new notes or rhythmic events begin.")
    o = A["onset"]
    fig = go.Figure()
    fig.add_scatter(x=o.x, y=o.high, mode="lines", line=dict(width=0), showlegend=False, hoverinfo="skip")
    fig.add_scatter(x=o.x, y=o.low, mode="lines", line=dict(width=0), fill="tonexty", fillcolor="rgba(229,170,36,.20)", showlegend=False, hoverinfo="skip")
    fig.add_scatter(x=o.x, y=o.relative, mode="lines", line=dict(color=AUDIO_GOLD, width=3), showlegend=False,
                    text=[f"Onset rate {a_:.2f} SD<br>Relative to mean {r:+.1f}%" for a_, r in zip(o.x, o.relative)], hovertemplate="%{text}<extra></extra>")
    fig.update_layout(title="Global Chart Streams by Onset Rate", xaxis_title="Onset rate (standardised value)",
                      yaxis=dict(title="Difference in streams relative to the mean (%)", zeroline=True, zerolinecolor="#999"))
    show(audio_layout(fig, 390), "di_global_onset")

    st.markdown("### ② Audio Features and International Diffusion")
    c1, c2, c3 = st.columns(3)
    samples = {"All songs": "전체 곡", "Songs charting in only one country during the first week": "첫 주 1개국 차트 곡"}
    outcomes = {"Number of additional countries among entrants": "진입곡의 추가 국가 수", "Entry into a new country": "새 국가 진입 여부"}
    stages = {"Background factors": "배경 보정", "Including first-week chart behaviour": "첫 주 반응 추가"}
    sample = samples[c1.selectbox("Analysis sample", list(samples), key="di_sample")]
    outcome = outcomes[c2.selectbox("Outcome", list(outcomes), 0, key="di_outcome")]
    stage = stages[c3.selectbox("Covariate adjustment", list(stages), 1, key="di_stage")]
    limited, count = sample == "첫 주 1개국 차트 곡", outcome == "진입곡의 추가 국가 수"
    src = A["count_single" if limited else "count"] if count else A["forest_single" if limited else "forest"]
    x = src[(src.stage == stage) & np.isfinite(src["or"]) & np.isfinite(src.low) & np.isfinite(src.high)].copy()
    c1, c2 = st.columns([4, 1])
    if not len(x):
        c1.warning("No regression results are available for these settings.")
    else:
        x["label"] = x.feature.map(Z_LABEL); x = x.sort_values("or")
        fig = audio_forest(x, "or", "low", "high", 1, 11)
        fig.update_layout(title="Audio Features and International Diffusion", yaxis_title="",
                          xaxis=dict(title="Incidence rate ratio (IRR) for additional countries" if count else "Odds ratio for new-country entry (OR)", type="log"))
        with c1: show(audio_layout(fig, 540), "di_expansion_forest")
    m = src[(src.stage == stage) & (src.feature == "z_lowlevel_spectral_centroid_mean")]
    if len(m) and np.isfinite(m["or"].iloc[0]):
        ratio, qv = m["or"].iloc[0], m.q.iloc[0]; sig = np.isfinite(qv) and qv < 0.05
        cls = "d1-neu" if not sig else ("d1-neg" if ratio < 1 else "d1-pos")
        c2.markdown(f"<div class='d1-audio-result'><div class='d1-audio-result-label'>International diffusion · Spectral centroid</div>"
                    f"<div class='d1-audio-result-value {cls}'>{100 * (ratio - 1):+.0f}%</div><div class='d1-audio-result-unit'>"
                    f"{'Additional countries among entrants' if count else 'Odds of entering a new country'}</div><div class='d1-audio-result-detail'>"
                    f"{f'Per 1 SD increase · FDR q={qv:.3f}' if sig else 'Not statistically significant after FDR correction'}</div></div>", unsafe_allow_html=True)
    y = src[(src.stage == stage) & np.isfinite(src.q)]; s = y[y.q < 0.05]
    if not len(s):
        note("None of the 11 representative audio features meets the FDR threshold (q < 0.05) under these settings.")
    else:
        s = s.loc[s.q.idxmin()]
        note(f"Strongest association under these settings: {Z_LABEL[s.feature]} · ratio {s['or']:.2f} (95% CI {s.low:.2f}–{s.high:.2f}, q={s.q:.3f}).")
    note("After adjusting for first-week chart behaviour, spectral brightness was negatively associated with the number of additional countries among songs "
         "that entered a new country chart. No audio feature was significant for entry into a new country after FDR correction.")

    st.markdown("### ③ What Helps Predict International Diffusion?")
    cvs = samples[st.selectbox("Prediction sample", list(samples), 0, key="di_cv_sample")]
    x = (A["cv_single"] if cvs == "첫 주 1개국 차트 곡" else A["cv"]).copy()
    x["model"] = ["A · Background", "B · Background + first week", "C · B + 11 audio features", "D · B + audio PCA"]
    fig = go.Figure()
    fig.add_scatter(x=x.roc_auc, y=x.model, mode="markers+text", name="ROC-AUC", marker=dict(color=AUDIO_GREEN, size=13), text=[f"{v:.3f}" for v in x.roc_auc],
                    textposition="middle right", textfont=dict(color=AUDIO_GREEN), hovertemplate="%{y}: %{text}<extra></extra>")
    fig.add_scatter(x=x.pr_auc, y=x.model, mode="markers+text", name="PR-AUC", marker=dict(color=AUDIO_PURPLE, size=13, symbol="diamond"),
                    text=[f"{v:.3f}" for v in x.pr_auc], textposition="middle right", textfont=dict(color=AUDIO_PURPLE), hovertemplate="%{y}: %{text}<extra></extra>")
    fig.update_layout(title="Predictive Performance for Entry into a New Country", xaxis=dict(title="Artist-grouped 5-fold Cross-validation score", range=[0, 1]),
                      yaxis=dict(title="", autorange="reversed"), legend=dict(orientation="h", x=0, y=-0.46, yanchor="top"))
    show(audio_layout(fig, 460, dict(l=210, r=45, t=85, b=145)), "di_cv")
    note("Artist-grouped 5-fold Cross-validation. ROC-AUC measures ranking discrimination; PR-AUC evaluates detection of the less common entry events.")
    st.success("**Adding first-week chart behaviour improved predictive performance, whereas adding audio features provided no clear additional improvement.**")


# ---- 연구 결과 ------------------------------------------------------------------------------
def result_auc_fig(W):
    labels = ["Day one", "Day one + early diffusion"]
    before, after = W["auc"].auc.iloc[[1, 3]].to_numpy(), W["auc"].auc.iloc[[2, 4]].to_numpy(); gn = W["gain"]
    hover = [f"{l}<br>AUC gain {d:+.4f}<br>95% CI for the gain: {a:+.4f} to {b:+.4f}" for l, d, a, b in zip(labels, gn["diff"], gn.lo, gn.hi)]
    fig = go.Figure()
    for i in range(2):
        fig.add_scatter(x=[before[i], after[i]], y=[labels[i]] * 2, mode="lines", line=dict(color="#A9CDB8", width=5), showlegend=False, hoverinfo="skip")
    fig.add_scatter(x=before, y=labels, mode="markers+text", name="Before adding persistence", marker=dict(color="#697A70", symbol="circle", size=12),
                    text=[f"{v:.3f}" for v in before], textposition="bottom center", hovertext=hover, hoverinfo="text+x")
    fig.add_scatter(x=after, y=labels, mode="markers+text", name="With first-week persistence", marker=dict(color="#14633F", symbol="diamond", size=13),
                    text=[f"{v:.3f}" for v in after], textposition="top center", hovertext=hover, hoverinfo="text+x")
    layout(fig, height=260)
    fig.update_layout(margin=dict(t=20, b=85, l=10, r=25), legend=dict(orientation="h", y=-0.45, font=dict(size=10)),
                      xaxis=dict(title="ROC-AUC: Ranking ability", range=[before.min() - 0.02, after.max() + 0.025]),
                      yaxis=dict(automargin=True, categoryorder="array", categoryarray=list(reversed(labels)), range=[-0.5, 1.5], autorange=False))
    return fig


def finding_row(label, title, number, unit, tag, fig, k):
    with st.container(border=True):
        a, b = st.columns([0.9, 1.8], vertical_alignment="center")
        a.markdown(f"<span class='d1r-rq-label'>{label}</span><h3 style='font-size:21px'>{title}</h3><div class='d1r-finding-number'>{number}</div>"
                   f"<span class='d1r-finding-unit'>{unit}</span><span class='d1r-tag'>{tag}</span>", unsafe_allow_html=True)
        with b:
            fig.update_layout(height=260, margin=dict(t=30, b=65, l=10, r=25), font=dict(color="#26312B"), title="")
            show(fig, k)


def limit_card(num, title, body):
    return f"<div class='d1r-limit-card'><div class='d1r-limit-heading'><span class='d1r-limit-number'>{num}</span><h4>{title}</h4></div>{body}</div>"


def render_findings(D):
    W = D["W"]; A = D["audio"]; cv = A["cv"]
    st.markdown("## What Did We Find?")
    html("<div class='d1r-rq-context'><strong>First-market chart days, days 1–7 → New-country entry, days 8–90</strong></div>")
    z = W["models"]
    finding_row("RQ1: ADJUSTMENT", "Association remains after adjustment", f"{z.est.iloc[3]:+.3f}", "additional countries per extra first-week day", "Starting conditions + artist + label",
                range_fig(["Unadjusted", "Day-one conditions", "Artist history added", "Label added"], z.est, z.lo, z.hi, "+.3f", "",
                          "Additional countries per extra first-week day", 260, hover="Estimate"), "d1r_result_models")
    q = W["quiet_fit"].iloc[0]
    finding_row("RQ2: SUBGROUP CHECK", "Smaller association without early diffusion", f"{q.est:+.3f}", "additional countries per extra first-week day",
                "Separate subgroup: No new entry on days 2–7",
                range_fig([f"All adjusted tracks<br>{fmt_int(W['n_same'])} tracks", f"No early diffusion<br>{fmt_int(W['n_quiet'])} tracks"],
                          [z.est.iloc[3], q.est], [z.lo.iloc[3], q.lo], [z.hi.iloc[3], q.hi], "+.3f", "", "Additional countries per extra first-week day", 260,
                          hover="Estimate"), "d1r_result_quiet")
    finding_row("RQ3: PREDICTION", "A small gain from adding persistence", f"{W['gain']['diff'].iloc[0]:+.3f} AUC", "when added to day-one information",
                "Artist-grouped cross-validation", result_auc_fig(W), "d1r_result_auc")
    html("<div class='d1r-results-takeaway'><strong>Persistence adds information, with limits</strong><span>RQ1: Association after adjustment</span><span>RQ2: Smaller in a separate subgroup</span>"
         "<span>RQ3: Small added prediction gain</span></div>")
    note("Association ≠ causation; AUC ≠ classification accuracy")
    with st.expander("Interpretation & prediction uncertainty"):
        for f in D["copy"]["findings"]:
            st.write(f["text"])

    with st.container(border=True):
        st.markdown("### Finding 4: Beyond Chart Behaviour")
        st.markdown(f"**Audio-matched sample: {fmt_int(len(A['songs']))} tracks: 830 input features → {D['audio_k']} PCs retaining 90% of variance**")
        st.write("Tracks with and without later diffusion did not form clearly separated groups in the PCA space.")
        st.markdown("**Onset rate: Approximately 41% higher Global streams**")
        st.write("A one-standard-deviation higher onset rate was associated with higher Global streaming performance. The positive association remained "
                 "significant after multiple-testing adjustment (FDR q = 0.028).")
        st.markdown("**Spectral brightness: Approximately 28% fewer additional countries**")
        st.write("After accounting for first-week chart behaviour, brighter tracks were associated with fewer additional countries among tracks that entered a new country.")
        st.markdown(f"**ROC-AUC: First-week behaviour {cv.roc_auc.iloc[1]:.3f} → Representative audio features {cv.roc_auc.iloc[2]:.3f} → Full audio PCA {cv.roc_auc.iloc[3]:.3f}**")
        st.write("Some individual audio features showed associations, but adding audio information did not improve new-country entry prediction in this matched sample.")
        html("<p style='color:#166345;'>The audio-matched sample differs from the earlier new-release sample. Therefore, we focus on changes in predictive performance "
             "after adding audio features rather than directly comparing scores across the two analyses.</p>")

    with st.container(border=True):
        st.markdown("### Research limitations & the next question")
        with st.expander("Research limitations"):
            html("<div style='display:flex;flex-direction:column;gap:6px;margin:12px 0 24px;color:#52685B'><strong style='font-size:20px;color:#26312B'>"
                 "What these results can support</strong><span>Four boundaries for interpreting the findings</span></div><div class='d1r-limit-grid'>"
                 + limit_card("1.", "Chart entry is our observation",
                              "<div class='d1r-boundary'><div><span>OBSERVED</span><strong>National chart records</strong></div><div><span>OUTSIDE THE DATA</span>"
                              "<strong>All releases and all listening</strong></div></div><ul><li>First observed entry may not be the true debut.</li>"
                              "<li>Missing chart days are unknown, not zero.</li><li>Market entry does not identify listener movement or artist nationality.</li></ul>")
                 + limit_card("2.", "Different samples answer different questions",
                              f"<div class='d1r-sample-strip'><div><strong>{fmt_int(D['meta']['eda_n'])}</strong><span>Descriptive track sample</span></div>"
                              f"<div><strong>{fmt_int(W['n'])}</strong><span>New-release RQ tracks</span></div><div><strong>{fmt_int(len(A['songs']))}</strong>"
                              f"<span>Audio-matched tracks</span></div></div><div class='d1r-note'>Adjusted / prediction sample: {fmt_int(W['n_same'])} tracks</div>"
                              "<div class='d1r-limit-emphasis'>Scores across these samples are not directly comparable.</div>")
                 + limit_card("3.", "Association does not establish a cause",
                              "<div class='d1r-association'><span>First-week persistence</span><strong>↔</strong><span>Later country entry</span></div>"
                              "<div class='d1r-limit-emphasis'>Observed association ≠ causal effect</div><ul><li>Adjustment accounts for measured starting conditions.</li>"
                              "<li>Unmeasured differences can still affect the relationship.</li><li>The subgroup reduction is not a causal mediation percentage.</li></ul>")
                 + limit_card("4.", "Cross-validation is not a future test",
                              "<div class='d1r-note'>Artist-grouped 5-fold cross-validation</div><div class='d1r-folds'>"
                              + "".join(f"<span>Fold {i}</span>" for i in range(1, 6)) + "</div><div class='d1r-future-boundary'><strong>Later releases</strong>"
                              "<span>External time-based test not performed</span></div><div class='d1r-limit-emphasis'>AUC measures ranking ability, not percentage correct.</div>")
                 + "</div><div class='d1r-note' style='margin:22px 0'>Interpret within the observed periods, follow-up windows and cohort definitions.</div>")
        html("<div class='d1r-bridge-heading'><span>FROM TRACKS TO COUNTRY RELATIONSHIPS</span><h4>Which tracks spread — and where do they go?</h4></div>"
             "<div class='d1r-bridge-grid'><div class='d1r-bridge-node'><span class='d1r-kicker'>DATA1</span><h4>Which tracks spread?</h4>"
             "<div class='d1r-bridge-unit'>Unit: individual tracks</div>"
             "<div style='border-top:1px solid #D8E5DC;margin-top:18px;padding-top:12px;'><strong style='color:#14633F;'>Chart Behaviour</strong>"
             "<ul><li>Early popularity</li><li>First-week persistence</li><li>Later country entry</li></ul></div>"
             "<div style='border-top:1px solid #D8E5DC;margin-top:18px;padding-top:12px;'><strong style='color:#14633F;'>Audio Features</strong>"
             "<ul><li>Audio patterns (PCA)</li><li>Popularity and diffusion</li><li>Predictive performance</li></ul></div></div>"
             "<div class='d1r-bridge-gap'><span class='d1r-kicker'>THE NEXT QUESTION</span><strong>Where does diffusion go?</strong><span class='d1r-bridge-arrow'>→</span>"
             "<span>Beyond chart behaviour and audio features, how are country connections related to music diffusion?</span></div>"
             "<div class='d1r-bridge-node d1r-bridge-destination'><span class='d1r-kicker'>DATA2</span><h4>How are countries connected?</h4>"
             "<div class='d1r-bridge-unit'>Unit: relationships between countries</div><ul><li>Country-to-country flows</li><li>Human migration</li><li>Shared language</li></ul></div></div>")


def render_data1():
    D = load()
    html(CSS)
    st.markdown("### Data 1 · Early Chart Behaviour and Later Diffusion")
    html("<div class='d1r-main-question'>Does first-week chart persistence provide information about later country entry?</div>")
    t_eda, t_rq, t_audio, t_res = st.tabs(["EDA", "RQ1 · RQ2 · RQ3", "Audio Features", "Research Findings"])
    with t_eda:
        render_eda(D)
    with t_rq:
        render_rq(D)
    with t_audio:
        render_audio(D)
    with t_res:
        render_findings(D)
