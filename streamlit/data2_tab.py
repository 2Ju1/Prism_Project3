"""Data 2 탭: R Shiny(app.R)의 data2_ui()와 Data 2 서버 부분을 그대로 옮긴 것.

① 곡 하나 따라가기 → ② 이주민 길과 곡 길(원 두 개 + 나라 지도) → ③ 이주민 수 × 조건 히트맵
→ ④ 출발 나라에서 먼저 뜬 곡 히트맵(버튼 + 칸 클릭). 숫자와 문구는 Shiny와 같다.
"""
from pathlib import Path

import numpy as np
import pandas as pd
import plotly.graph_objects as go
from plotly.subplots import make_subplots
import streamlit as st

ROOT = Path(__file__).resolve().parent
LANG_DIR = ROOT / "analysis_data" / "02_derived" / "migration_network" / "language_analysis"
MATCHED = ROOT / "analysis_data" / "02_derived" / "migration_network" / "matched_markets.csv"
D2_DIR = ROOT / "data2"

NAMES_EN = dict(AE="UAE", AR="Argentina", AT="Austria", AU="Australia", BE="Belgium", BG="Bulgaria", BO="Bolivia", BR="Brazil", BY="Belarus",
                CA="Canada", CH="Switzerland", CL="Chile", CO="Colombia", CR="Costa Rica", CZ="Czechia", DE="Germany", DK="Denmark",
                DO="Dominican Rep.", EC="Ecuador", EE="Estonia", EG="Egypt", ES="Spain", FI="Finland", FR="France", GB="UK", GR="Greece",
                GT="Guatemala", HK="Hong Kong", HN="Honduras", HU="Hungary", ID="Indonesia", IE="Ireland", IL="Israel", IN="India",
                IS="Iceland", IT="Italy", JP="Japan", KR="South Korea", KZ="Kazakhstan", LT="Lithuania", LU="Luxembourg", LV="Latvia",
                MA="Morocco", MX="Mexico", MY="Malaysia", NG="Nigeria", NI="Nicaragua", NL="Netherlands", NO="Norway", NZ="New Zealand",
                PA="Panama", PE="Peru", PH="Philippines", PK="Pakistan", PL="Poland", PT="Portugal", PY="Paraguay", RO="Romania",
                SA="Saudi Arabia", SE="Sweden", SG="Singapore", SK="Slovakia", SV="El Salvador", TH="Thailand", TR="Turkey", TW="Taiwan",
                UA="Ukraine", US="US", UY="Uruguay", VE="Venezuela", VN="Vietnam", ZA="South Africa")
BLOC_EN = {"기타": "Other", "네덜란드어": "Dutch", "독일어": "German", "러시아어": "Russian", "스웨덴어": "Swedish", "스페인어": "Spanish",
           "아랍어": "Arabic", "영어": "English", "중국어": "Chinese", "포르투갈어": "Portuguese", "프랑스어": "French"}
LANG_NAME = dict(es="Spanish", en="English", pt="Portuguese", fr="French", de="German", nl="Dutch", sv="Swedish", ar="Arabic", zh="Chinese",
                 ru="Russian", ms="Malay", it="Italian", qu="Quechua", hi="Hindi", ur="Urdu", fil="Filipino", uk="Ukrainian", lv="Latvian",
                 et="Estonian", lt="Lithuanian", kk="Kazakh", ko="Korean", ja="Japanese", th="Thai", vi="Vietnamese", id="Indonesian",
                 cs="Czech", sk="Slovak", nb="Norwegian", nn="Norwegian", no="Norwegian", bg="Bulgarian", ta="Tamil", tzm="Tamazight",
                 gn="Guarani", el="Greek")
LANG_COLORS = ["#5B7DB1", "#D9822B"]   # [다른 말, 같은 말]
RING_MIGRANT = "#6B7480"
SONG_COLOR = "#2B7A9B"
BOTH_COLOR = "#111111"
HOME_COLOR = "#0B5D7A"
GEO_LAYOUT = dict(showland=True, landcolor="#F1F3F5", showcountries=True, countrycolor="#D0D4D9", projection_type="natural earth")
D2_SONG_MIN_EXPECTED = 20
D2_FOCUS_N = 6
D2_CIRCLE_N = 30
D2_ALL = "ALL"
CX = 2.35
GRID_MIN_PAIRS = 20
GRID_SPLITS = {"All pairs": "none", "Split by language": "lang", "Split by language and distance": "both"}
MIGRATION_LEVELS_EN = ["Very few", "Few", "Medium", "Many", "Very many"]
DIST_EN = {"가까움": "Near", "중간": "Mid", "멂": "Far"}
HOME_MODES = {"All songs": "obs_c", "Passing-through hits": "pass_c", "First-hit songs": "home_c"}
HOME_DEF = {"obs_c": "Every song that charted in the start country and then entered the destination's chart for the first time.",
            "pass_c": "Songs that had charted somewhere else first, or debuted in several countries on the same day.",
            "home_c": "Songs whose first chart day was in the start country alone, before any other country. This does not mean the song was made there."}
DIST_COLORS = {"Near": "#08306B", "Mid": "#2171B5", "Far": "#6BAED6"}
HOME_MIN_SONGS = 30
JOURNEY_HOOK, JOURNEY_END = "No se habla de Bruno", "Jugaste y Sufrí"
DIVERGING = [[0, "#2166AC"], [0.5, "#F7F7F7"], [1, "#B2182B"]]


def en(code):
    return NAMES_EN.get(code, code)


def fmt_int(x):
    return f"{int(round(x)):,}"


def lang_name(codes):
    out = []
    for c in codes.split():
        n = LANG_NAME.get(c, c)
        if n not in out:
            out.append(n)
    return ", ".join(out)


# ---- 자료 -------------------------------------------------------------------------------
@st.cache_resource(show_spinner="Loading Data 2...")  # 읽기만 하므로 복사하지 않고 같은 자료를 씀
def load():
    pairs = pd.read_csv(LANG_DIR / "language_pair_features.csv")
    lookup = pd.read_csv(LANG_DIR / "market_language_lookup.csv")
    iso = pd.read_csv(MATCHED).set_index("spotify_iso2")["migration_iso3"].to_dict()
    official = {m: o.split() for m, o in zip(lookup.market, lookup.official_languages)}
    # ④: 차트 시작일 기록을 뺀 넘어간 곡 수와 그중 출발 나라에서 먼저 뜬 곡 수
    ph = pd.read_csv(D2_DIR / "pair_home.csv").fillna({"examples": ""})
    pairs = pairs.merge(ph.rename(columns={"examples": "home_ex"}), on=["source_market", "target_market"], how="left")
    pairs["pass_c"] = pairs.obs_c - pairs.home_c
    for col in ["obs_c", "home_c", "pass_c"]:
        out = pairs.groupby("source_market")[col].sum(); inn = pairs.groupby("target_market")[col].sum()
        pairs["exp_" + col] = pairs.source_market.map(out) * pairs.target_market.map(inn) / pairs[col].sum()
    # 두 나라 사이 길: A→B와 B→A를 합친다
    p = pairs.copy()
    p["a"] = np.minimum(p.source_market, p.target_market); p["b"] = np.maximum(p.source_market, p.target_market)
    u = p.groupby(["a", "b"], as_index=False).agg(obs=("chart_transition_tracks", "sum"), exp=("expected_transitions", "sum"),
                                                  mig=("migration_flow_estimate", "sum"), mexp=("expected_migration", "sum"),
                                                  shared_official_language=("shared_official_language", "first"))
    u["song"] = u.obs / u.exp; u["people"] = u.mig / u.mexp; u["key"] = u.a + " " + u.b
    u["common"] = [" ".join(x for x in official[a] if x in official[b]) for a, b in zip(u.a, u.b)]
    journeys = pd.read_csv(D2_DIR / "song_journeys.csv")
    return dict(pairs=pairs, lookup=lookup, iso=iso, official=official, u=u, journeys=journeys, circle=circle_groups(lookup))


def circle_groups(lk):
    key = np.where(lk.language_bloc == "기타", np.where(lk.un_region == "Europe", "Other · Europe", "Other · Asia"),
                   lk.language_bloc.map(BLOC_EN) + "-speaking")
    size = pd.Series(key).value_counts()
    ord_ = sorted(size.index, key=lambda g: (-size[g], g))
    g = pd.DataFrame({"market": lk.market, "group": key, "region": lk.un_region})
    g["o"] = g.group.map({k: i for i, k in enumerate(ord_)})
    g = g.assign(n=g.market.map(en).str.lower()).sort_values(["o", "region", "n"]).reset_index(drop=True)
    slot = np.arange(len(g)) + g.o.to_numpy()
    g["angle"] = np.pi / 2 - 2 * np.pi * slot / (len(g) + len(ord_))
    g["x"] = np.cos(g.angle); g["y"] = np.sin(g.angle)
    return g


def top_links(u, layer, n):
    if layer == "songs":
        u = u[u.exp >= D2_SONG_MIN_EXPECTED]
    return u.sort_values("song" if layer == "songs" else "people", ascending=False, kind="stable").head(n)


def focus_links(u, layer, focus, n):
    return top_links(u[(u.a == focus) | (u.b == focus)], layer, n)


def market_choices(lookup):
    lab = {m: en(m) if b == "기타" else f"{en(m)} ({BLOC_EN[b]}-speaking)" for m, b in zip(lookup.market, lookup.language_bloc)}
    return sorted(lab, key=lambda m: lab[m]), lab


# ---- ① 곡 하나 따라가기 -------------------------------------------------------------------
def journey_groups(D, title, k=5):
    j = D["journeys"][D["journeys"].title == title]
    origin = j.country[j.day == 0].iloc[0]
    lk = D["lookup"]
    live = set(lk.market[pd.to_datetime(lk.chart_start_date) < pd.to_datetime(j.date[j.day == 0].iloc[0])])
    pr = D["pairs"]
    both = pr[(pr.source_market == origin) | (pr.target_market == origin)]
    other = np.where(both.source_market == origin, both.target_market, both.source_market)
    flow = both.migration_flow_estimate.groupby(other).sum()
    flow = flow[flow.index.isin(live)].sort_values(ascending=False, kind="stable")
    langs = j.song_lang.iloc[0].split()
    same = [m for m in lk.market if any(o in langs for o in D["official"][m]) and m in live and m != origin]
    song_lang = {"es": "Spanish", "pt": "Portuguese", "en": "English"}.get(langs[0], langs[0])
    lang_label = f"{song_lang}-speaking countries" if title in (JOURNEY_HOOK, JOURNEY_END) else f"Countries sharing a language with {en(origin)}"
    return dict(j=j, origin=origin, migrant=list(flow.index[:k]), same=same, lang_label=lang_label)


def journey_summary(D, title, k):
    g = journey_groups(D, title, k); got = set(g["j"].country)
    mo = [m for m in g["migrant"] if m not in g["same"]]; bo = [m for m in g["migrant"] if m in g["same"]]
    lo = [m for m in g["same"] if m not in g["migrant"]]

    def card(c, label, codes):  # 무리마다 '몇 곳 중 몇 곳에 올랐나'를 숫자와 짧은 막대로
        a, b = sum(x in got for x in codes), len(codes); w = round(100 * a / b) if b else 0
        return (f"<div style='flex:1; min-width:170px; border:2px solid {c}; border-radius:8px; padding:8px 12px;'>"
                f"<div style='font-size:13px; color:{c};'>{label}</div><div style='font-size:24px; font-weight:700; color:{c};'>{a}"
                f"<span style='font-size:15px; color:#777;'> of {b} charted</span></div>"
                f"<div style='height:8px; background:#EEF0F2; border-radius:4px;'><div style='width:{w}%; height:8px; background:{c}; border-radius:4px;'></div></div></div>")
    return (f"<p style='font-size:16px; margin-bottom:6px;'><b>{title}</b> · started in {en(g['origin'])} · reached {len(g['j']) - 1} other countries</p>"
            "<div style='display:flex; gap:12px; flex-wrap:wrap;'>"
            + card(RING_MIGRANT, "Top migrant partners only", mo) + card(BOTH_COLOR, "Both", bo) + card(LANG_COLORS[1], "Same language only", lo) + "</div>"
            f"<p style='color:#6c757d; margin-top:6px;'>Map: <b>outline</b> = countries we compare · <b style='color:{SONG_COLOR}'>filled</b> = countries where "
            "the song charted · ★ = start. One song is one example; ② checks all routes.</p>")


@st.cache_resource(show_spinner=False, max_entries=200)  # 같은 설정의 그림은 다시 만들지 않음
def journey_map(_D, title, k, show):
    D = _D
    g = journey_groups(D, title, k); j = g["j"]; iso = D["iso"]
    maxd = int(j.day.max())

    def frame_trace(f):
        s = j[j.day <= f]
        return go.Choropleth(locations=[iso[c] for c in s.country], locationmode="ISO-3", z=np.where(f - s.day < 3, 1, 0.45),
                             zmin=0, zmax=1, colorscale=[[0, "#BFDCE7"], [1, SONG_COLOR]], showscale=False,
                             marker_line_color="white", marker_line_width=0.5, name="Charted", hoverinfo="text",
                             text=[f"{en(c)} · charted on day {d} ({dt})" for c, d, dt in zip(s.country, s.day, s.date)])

    fig = go.Figure([frame_trace(maxd)])
    clear = [[0, "rgba(0,0,0,0)"], [1, "rgba(0,0,0,0)"]]

    def border(codes, color, width, name):
        if not codes:
            return
        fig.add_choropleth(locations=[iso[c] for c in codes], locationmode="ISO-3", z=[1] * len(codes), colorscale=clear, showscale=False,
                           marker_line_color=color, marker_line_width=width, text=[f"{en(c)} · {name}" for c in codes], hoverinfo="text", showlegend=False)
        fig.add_scattergeo(mode="lines", lon=[None, None], lat=[None, None], name=name, line=dict(color=color, width=4), hoverinfo="skip")

    border(g["migrant"] if "migrant" in show else [], RING_MIGRANT, 6 if "lang" in show else 3, f"Top {len(g['migrant'])} migrant partners of {en(g['origin'])}")
    border(g["same"] if "lang" in show else [], LANG_COLORS[1], 2.5, g["lang_label"])
    fig.add_scattergeo(mode="markers", lon=[None], lat=[None], name="Song charted (filled)", marker=dict(symbol="square", size=12, color=SONG_COLOR), hoverinfo="skip")
    fig.add_scattergeo(mode="markers", locations=[iso[g["origin"]]], locationmode="ISO-3", name=f"Start: {en(g['origin'])}", hoverinfo="name",
                       marker=dict(symbol="star", size=16, color="#111", line=dict(width=1, color="white")))
    fig.frames = [go.Frame(data=[frame_trace(f)], traces=[0], name=str(f)) for f in range(maxd + 1)]
    americas = j.country.iloc[0] in set(D["lookup"].market[D["lookup"].un_region == "Americas"])
    geo = (dict(center=dict(lon=-50, lat=5), projection=dict(type="natural earth", scale=1.6)) if americas
           else dict(projection=dict(type="natural earth", scale=1.05), lataxis=dict(range=[-56, 78])))
    fig.update_layout(
        geo={**GEO_LAYOUT, **geo, "showframe": False}, height=470, margin=dict(l=0, r=0, t=10, b=0),
        legend=dict(orientation="h", y=1.02, x=0, yanchor="bottom"),
        updatemenus=[dict(type="buttons", x=0, y=0, xanchor="left", yanchor="top", showactive=False,
                          buttons=[dict(label="▶ Play", method="animate",
                                        args=[None, dict(frame=dict(duration=160, redraw=True), transition=dict(duration=0), fromcurrent=False, mode="immediate")])])],
        sliders=[dict(active=maxd, x=0.1, len=0.9, y=0, currentvalue=dict(prefix="Day ", font=dict(size=15)),
                      steps=[dict(label=str(f), method="animate", args=[[str(f)], dict(mode="immediate", frame=dict(duration=0, redraw=True), transition=dict(duration=0))])
                             for f in range(maxd + 1)])])
    return fig


@st.cache_resource(show_spinner=False, max_entries=200)  # 같은 설정의 그림은 다시 만들지 않음
def journey_steps(_D, title, k):
    D = _D
    g = journey_groups(D, title, k); j = g["j"]; days = np.arange(int(j.day.max()) + 1)
    fig = go.Figure()
    for codes, color, name in [([m for m in g["same"] if m not in g["migrant"]], LANG_COLORS[1], "Same language only"),
                               ([m for m in g["migrant"] if m in g["same"]], BOTH_COLOR, "Both"),
                               ([m for m in g["migrant"] if m not in g["same"]], RING_MIGRANT, "Migrant partners only")]:
        y = [int(j.country[j.day <= d].isin(codes).sum()) for d in days]
        fig.add_scatter(x=days, y=y, mode="lines", line=dict(shape="hv", width=3, color=color), name=f"{name} (of {len(codes)})",
                        hovertemplate=f"Day %{{x}}: %{{y}}<extra>{name}</extra>")
    fig.update_layout(height=470, margin=dict(t=10), xaxis_title="Days since start", yaxis=dict(title="Countries charted", rangemode="tozero"),
                      legend=dict(orientation="h", y=-0.25, x=0))
    return fig


# ---- ② 원 두 개와 나라 지도 ---------------------------------------------------------------------
def chord(x0, y0, x1, y1, n=24):
    d = np.hypot(x1 - x0, y1 - y0); k = max(0, 1 - d / 2) * 0.9
    cx, cy = (x0 + x1) / 2 * k, (y0 + y1) / 2 * k; t = np.linspace(0, 1, n)
    return (1 - t) ** 2 * x0 + 2 * (1 - t) * t * cx + t ** 2 * x1, (1 - t) ** 2 * y0 + 2 * (1 - t) * t * cy + t ** 2 * y1


@st.cache_resource(show_spinner=False, max_entries=200)  # 같은 설정의 그림은 다시 만들지 않음
def circles(_D, n):
    D = _D
    u, g = D["u"], D["circle"]; pos = g.set_index("market")
    people, songs = top_links(u, "people", n), top_links(u, "songs", n)
    both = set(people.key) & set(songs.key)
    fig = go.Figure()

    def common_txt(c):
        return f"Same official language: {lang_name(c)}" if c else "Different official languages"

    for d, shift, layer in [(people, -CX, "people"), (songs, CX, "songs")]:
        v = d.song if layer == "songs" else d.people; vmax = v.max()
        for i in np.argsort(d.key.isin(both).to_numpy(), kind="stable"):
            r = d.iloc[i]; a, b = pos.loc[r.a], pos.loc[r.b]; xs, ys = chord(a.x, a.y, b.x, b.y)
            on = r.key in both
            col = BOTH_COLOR if on else (LANG_COLORS[int(r.shared_official_language)] if layer == "songs" else RING_MIGRANT)
            fig.add_scatter(x=xs + shift, y=ys, mode="lines", hoverinfo="text", showlegend=False, opacity=1 if on else 0.75,
                            line=dict(color=col, width=(1.2 + 3.5 * np.sqrt(v.iloc[i] / vmax)) * (1.3 if on else 1)),
                            text=f"{en(r.a)} – {en(r.b)}<br>Migrants: {r.people:.1f}× expected<br>Songs: {r.song:.1f}× expected<br>{common_txt(r.common)}"
                                 + ("<br><b>In both circles</b>" if on else ""))
    bk = people[people.key.isin(both)].copy()
    bk = bk.assign(sa=bk.a.map(en), sb=bk.b.map(en)).sort_values(["sa", "sb"])
    if len(bk):
        mid = np.array([[c[12] for c in chord(pos.loc[a].x, pos.loc[a].y, pos.loc[b].x, pos.loc[b].y)] for a, b in zip(bk.a, bk.b)])
        for s in (-CX, CX):
            fig.add_scatter(x=mid[:, 0] + s, y=mid[:, 1], mode="markers+text", text=[str(i + 1) for i in range(len(bk))],
                            marker=dict(size=17, color="white", line=dict(width=2, color=BOTH_COLOR)), textfont=dict(size=11, color=BOTH_COLOR),
                            hoverinfo="text", showlegend=False,
                            hovertext=[f"{i + 1}. {a} – {b} (in both circles)" for i, (a, b) in enumerate(zip(bk.sa, bk.sb))])
    for shift, d in [(-CX, people), (CX, songs)]:
        has = g.market.isin(set(d.a) | set(d.b))
        fig.add_scatter(x=g.x + shift, y=g.y, mode="markers", customdata=g.market, hoverinfo="text", showlegend=False,
                        marker=dict(size=np.where(has, 9, 5), color=np.where(has, "#444444", "#C8CDD3"), line=dict(width=1, color="white")),
                        text=[f"{en(m)} ({gr})" for m, gr in zip(g.market, g.group)])
    lab = g.groupby("group").agg(x=("x", "mean"), y=("y", "mean"), n=("market", "size")).reset_index()
    lab = lab[lab.n >= 3]
    r = np.hypot(lab.x, lab.y); lab["x"] = lab.x / r * 1.12; lab["y"] = lab.y / r * 1.12
    lab["anchor"] = np.where(lab.x < -0.3, "right", np.where(lab.x > 0.3, "left", "center"))
    n_song_ok = int((u.exp >= D2_SONG_MIN_EXPECTED).sum())
    chance = int((people.exp >= D2_SONG_MIN_EXPECTED).sum()) * len(songs) / n_song_ok
    same_p, same_s = int((people.shared_official_language == 1).sum()), int((songs.shared_official_language == 1).sum())
    ratio_txt = f" · {len(both) / chance:.0f}× chance, from only {len(both)} routes" if chance > 0 else ""
    items = [f"<b>{i + 1}</b> {a} – {b}" for i, (a, b) in enumerate(zip(bk.sa, bk.sb))] or ["none"]
    both_list = "<br>".join("     ".join(items[i:i + 4]) for i in range(0, len(items), 4))
    ann = [dict(x=x + s, y=y, text=t, xanchor=a, showarrow=False, font=dict(size=13, color="#666"))
           for s in (-CX, CX) for x, y, t, a in zip(lab.x, lab.y, lab.group, lab.anchor)]
    ann += [dict(x=-CX, y=1.75, text=f"<b>Same language: {same_p}/{n}</b>", showarrow=False, font=dict(size=22, color=RING_MIGRANT)),
            dict(x=CX, y=1.75, text=f"<b>Same language: {same_s}/{n}</b>", showarrow=False, font=dict(size=22, color=LANG_COLORS[1])),
            dict(x=-CX, y=1.4, text=f"<b>Top {n} routes: migrants vs expected</b>", showarrow=False, font=dict(size=15, color=RING_MIGRANT)),
            dict(x=CX, y=1.4, text=f"<b>Top {n} routes: songs vs expected</b>", showarrow=False, font=dict(size=15, color=LANG_COLORS[1])),
            dict(x=0, y=-1.3, yanchor="top", showarrow=False, font=dict(size=13, color=BOTH_COLOR),
                 text=f"<b>In both circles: {len(both)} routes</b> <span style='color:#777'>(by chance ≈ {chance:.1f}{ratio_txt})</span><br>{both_list}"),
            dict(x=0, y=-1.95, showarrow=False, font=dict(size=13),
                 text=(f"<span style='color:{RING_MIGRANT}'>━</span> Migrant route   <span style='color:{LANG_COLORS[1]}'>━</span> Song route · same language   "
                       f"<span style='color:{LANG_COLORS[0]}'>━</span> Song route · different language   <span style='color:{BOTH_COLOR}'>━</span> Overlap"))]
    # 넓은 화면에서 원이 작아지지 않게 그림 크기를 정해 둔다 (가로 8.9칸 × 세로 3.7칸, 한 칸 ≈ 130px)
    fig.update_layout(annotations=ann, width=1150, height=530, margin=dict(l=0, r=0, t=0, b=0), plot_bgcolor="white", dragmode=False,
                      xaxis=dict(visible=False, range=[-CX - 2.1, CX + 2.1], fixedrange=True),
                      yaxis=dict(visible=False, range=[-2.1, 1.95], scaleanchor="x", fixedrange=True))
    return fig


def add_route(fig, iso, a, b, color, width, opacity, hover):
    fig.add_scattergeo(mode="lines", locations=[iso[a], iso[b]], locationmode="ISO-3", line=dict(width=width, color=color), opacity=opacity,
                       text=hover, hoverinfo="text", showlegend=False)


@st.cache_resource(show_spinner=False, max_entries=200)  # 같은 설정의 그림은 다시 만들지 않음
def network(_D, focus, n_focus):
    D = _D
    u, iso = D["u"], D["iso"]; all_view = focus == D2_ALL
    people = top_links(u, "people", 20) if all_view else focus_links(u, "people", focus, n_focus)
    songs = top_links(u, "songs", 20) if all_view else focus_links(u, "songs", focus, n_focus)
    hover = lambda e: (f"{en(e.a)} – {en(e.b)}<br>Migrants: {e.people:.1f}× expected ({fmt_int(e.mig)} people)<br>Songs: {e.song:.1f}× expected "
                       f"({fmt_int(e.obs)} songs)<br>" + (f"Same official language: {lang_name(e.common)}" if e.common else "Different official languages"))
    fig = go.Figure()
    pm, sm = max(people.people.max(), 1), max(songs.song.max(), 1)
    both = set(people.key) & set(songs.key)
    for e in people.itertuples():
        if e.key not in both:
            add_route(fig, iso, e.a, e.b, RING_MIGRANT, 1.5 + 3 * np.sqrt(e.people / pm), 0.75, hover(e))
    for e in songs.itertuples():
        add_route(fig, iso, e.a, e.b, BOTH_COLOR if e.key in both else LANG_COLORS[int(e.shared_official_language)], 1.5 + 3 * np.sqrt(e.song / sm), 0.95, hover(e))
    for c, name in [(RING_MIGRANT, "Migrant route"), (LANG_COLORS[1], "Song route · same language"), (LANG_COLORS[0], "Song route · different language"),
                    ("#111111", "Overlap (migrant and song route)")]:
        fig.add_scattergeo(mode="lines", lon=[None, None], lat=[None, None], line=dict(width=4, color=c), name=name, hoverinfo="skip")
    edges = pd.concat([people, songs]).drop_duplicates("key")
    if not all_view:
        other = lambda d: list(np.where(d.a == focus, d.b, d.a))
        pp, ss = other(people), other(songs)
        lab = list(dict.fromkeys(ss + pp))
        col = ["#111111" if (l in ss and l in pp) else (LANG_COLORS[int(songs.shared_official_language.iloc[ss.index(l)])] if l in ss else RING_MIGRANT) for l in lab]
        fig.add_scattergeo(mode="text", locations=[iso[l] for l in lab], locationmode="ISO-3", text=[en(l) for l in lab], textposition="top center",
                           textfont=dict(size=13, color=col), hoverinfo="skip", showlegend=False)
    nodes = sorted(set(u.a) | set(u.b)) if all_view else sorted({focus} | set(edges.a) | set(edges.b))
    deg = pd.Series(list(edges.a) + list(edges.b)).value_counts().reindex(nodes, fill_value=0)
    fig.add_scattergeo(mode="markers", locations=[iso[m] for m in nodes], locationmode="ISO-3", customdata=nodes, hoverinfo="text", showlegend=False,
                       text=[f"{en(m)} · {deg[m]} routes here" for m in nodes],
                       marker=dict(size=[15 if m == focus else 5 + 1.5 * np.sqrt(deg[m]) for m in nodes],
                                   color=["#111" if m == focus else "#555" for m in nodes], symbol=["star" if m == focus else "circle" for m in nodes],
                                   line=dict(width=1, color="white")))
    geo = {**GEO_LAYOUT, "lataxis": dict(range=[-56, 78])} if all_view else {**GEO_LAYOUT, "fitbounds": "locations"}
    fig.update_layout(geo=geo, height=520, margin=dict(l=0, r=0, t=10, b=0), legend=dict(orientation="h", y=-0.02, x=0))
    return fig


def net_title(D, f, k):
    if f == D2_ALL:
        return "<div style='margin-top:28px; font-size:17px;'>All countries</div>"
    u = D["u"]
    n_both = len(set(focus_links(u, "people", f, k).key) & set(focus_links(u, "songs", f, k).key))
    n_partner = len(set(u.a[u.b == f]) | set(u.b[u.a == f]))
    return (f"<div style='margin-top:28px; font-size:17px;'><b>{en(f)}</b> <span style='border:2px solid #111; border-radius:6px; padding:2px 8px; "
            f"margin-left:8px;'><b>{n_both}/{k}</b> overlapping routes</span> <span style='color:#777; font-size:14px;'>by chance ≈ {k * k / n_partner:.1f}</span></div>")


# ---- ③ 이주민 수 × 조건 히트맵 -------------------------------------------------------------
def grid_rows(pr, split):
    same = pr.shared_official_language == 1
    if split == "none":
        return {"All country pairs": pd.Series(True, index=pr.index)}
    if split == "lang":
        return {"Same official language": same, "Different official languages": ~same}
    return {f"{DIST_EN[b]} · {'same' if s else 'different'} language": (pr.distance_band == b) & (same == s)
            for b in ["가까움", "중간", "멂"] for s in [True, False]}


def quintile_ticks(pr):
    lo = pr.groupby("migration_quintile").migration_flow_estimate.min(); hi = pr.groupby("migration_quintile").migration_flow_estimate.max()
    return [f"{MIGRATION_LEVELS_EN[c - 1]}<br>{fmt_int(lo[c])}–{fmt_int(hi[c])}" for c in range(1, 6)]


def heat_base(z, hov, ys, cells, texts, colors, shapes, rows, pr, clickable):
    # 클릭은 칸마다 놓은 투명한 네모(customdata)가 받는다. 안내 글도 그 네모에 달아야 클릭이 히트맵으로 새지 않는다.
    # 칸 숫자는 주석으로 써서, 칸을 고른 뒤에도 흐려지지 않게 한다.
    fig = go.Figure(go.Heatmap(x=list(range(1, 6)), y=ys, z=z, text=hov, hoverinfo="skip" if clickable else "text", xgap=3, ygap=3, zmin=-1.5, zmax=1.5,
                               colorscale=DIVERGING, colorbar=dict(title="Songs vs<br>expected", tickvals=[-1, 0, 1], ticktext=["½×", "1×", "2×"], len=0.9)))
    if clickable:
        fig.add_scatter(x=[c for _, c in cells], y=[ys[r] for r, _ in cells], mode="markers", customdata=[f"{r + 1}|{c}" for r, c in cells],
                        hovertext=[hov[r, c - 1] for r, c in cells], hoverinfo="text", showlegend=False,
                        marker=dict(size=60, symbol="square", color="rgba(0,0,0,0)"),
                        selected=dict(marker=dict(opacity=0)), unselected=dict(marker=dict(opacity=0)))
    fig.update_layout(annotations=[dict(x=c, y=ys[r], text=t, showarrow=False, font=dict(size=15, color=col))
                                   for (r, c), t, col in zip(cells, texts, colors)])
    fig.update_layout(shapes=shapes, margin=dict(t=10, l=10), dragmode=False,
                      xaxis=dict(title="Migrants between the two countries →", tickvals=list(range(1, 6)), ticktext=quintile_ticks(pr), fixedrange=True,
                                 showgrid=False, zeroline=False),
                      yaxis=dict(title="", tickvals=ys, ticktext=list(rows), fixedrange=True, showgrid=False, zeroline=False, automargin=True))
    return fig


def faint_rect(c, y):
    return dict(type="rect", xref="x", yref="y", x0=c - 0.5, x1=c + 0.5, y0=y - 0.5, y1=y + 0.5, fillcolor="rgba(255,255,255,0.65)", line_width=0)


@st.cache_resource(show_spinner=False, max_entries=200)  # 같은 설정의 그림은 다시 만들지 않음
def grid_figure(_D, split):
    D = _D
    pr = D["pairs"]; rows = grid_rows(pr, split); k = len(rows); names = list(rows); q = pr.migration_quintile
    ys = list(range(k, 0, -1))
    z = np.full((k, 5), np.nan); hov = np.full((k, 5), "", dtype=object); cells, texts, colors, shapes = [], [], [], []
    for r, nm in enumerate(names):
        for c in range(1, 6):
            s = pr[rows[nm] & (q == c)]
            if not len(s):
                continue
            v = s.observed_expected_ratio.median(); z[r, c - 1] = max(min(np.log2(v), 1.5), -1.5)
            top = s.sort_values("chart_transition_tracks", ascending=False, kind="stable").head(2)
            faint = len(s) < GRID_MIN_PAIRS
            hov[r, c - 1] = (f"{nm} · migrants: {MIGRATION_LEVELS_EN[c - 1]}<br>Songs: {v:.2f}× expected (median)<br>{len(s)} country pairs"
                             + (" (few pairs, faded)" if faint else "") + "<br>e.g. " + ", ".join(f"{en(a)} → {en(b)}" for a, b in zip(top.source_market, top.target_market)))
            cells.append((r, c)); texts.append(f"({v:.1f})" if faint else f"{v:.1f}"); colors.append("#9A9A9A" if faint else "#111")
            if faint:
                shapes.append(faint_rect(c, ys[r]))
    fig = heat_base(z, hov, ys, cells, texts, colors, shapes, rows, pr, clickable=False)
    um = pr[(pr.source_market == "US") & (pr.target_market == "MX")].observed_expected_ratio.iloc[0]
    um_row = {"none": 0, "lang": 1, "both": 1}[split]
    fig.add_annotation(x=5, y=ys[um_row] - 0.3, xref="x", yref="y", showarrow=False, font=dict(size=11, color="#111"), text=f"◆ US→Mexico {um:.2f}×")
    fig.update_layout(height=170 + 62 * k)
    return fig


# ---- ④ 출발 나라에서 먼저 뜬 곡 --------------------------------------------------------------
def home_rows(pr):
    same = pr.shared_official_language == 1
    return {"Same language (all distances)": same, "Different language · Near": ~same & (pr.distance_band == "가까움"),
            "Different language · Mid": ~same & (pr.distance_band == "중간"), "Different language · Far": ~same & (pr.distance_band == "멂")}


def home_cell(pr, r, c):
    rows = home_rows(pr)
    return pr[list(rows.values())[r - 1] & (pr.migration_quintile == c)]


@st.cache_resource(show_spinner=False, max_entries=200)  # 같은 설정의 그림은 다시 만들지 않음
def home_figure(_D, mode, sel):
    D = _D
    pr = D["pairs"]; rows = home_rows(pr); k = len(rows); names = list(rows); kind = {v: kk for kk, v in HOME_MODES.items()}[mode]
    ys = list(range(k, 0, -1))
    z = np.full((k, 5), np.nan); hov = np.full((k, 5), "", dtype=object); cells, texts, colors, shapes = [], [], [], []
    for r in range(k):
        for c in range(1, 6):
            s = home_cell(pr, r + 1, c); e = s["exp_" + mode].sum(); n = s[mode].sum()
            if not len(s) or e == 0:
                continue
            v = n / e; z[r, c - 1] = max(min(np.log2(v), 1.5), -1.5); faint = n < HOME_MIN_SONGS
            hov[r, c - 1] = (f"{names[r]} · migrants: {MIGRATION_LEVELS_EN[c - 1]}<br>{kind}: {v:.2f}× expected<br>({fmt_int(n)} songs, {len(s)} country pairs)"
                             + (" · few songs, faded" if faint else "") + "<br><i>click to see the routes</i>")
            cells.append((r, c)); texts.append(f"({v:.2f})" if faint else f"{v:.2f}")
            colors.append("#9A9A9A" if faint else ("white" if abs(np.log2(v)) > 0.9 else "#111"))
            if faint:
                shapes.append(faint_rect(c, ys[r]))
    shapes.append(dict(type="line", xref="paper", x0=0, x1=1, yref="y", y0=k - 0.5, y1=k - 0.5, line=dict(color="#333", width=2)))
    shapes.append(dict(type="rect", xref="x", yref="y", x0=sel[1] - 0.48, x1=sel[1] + 0.48, y0=ys[sel[0] - 1] - 0.48, y1=ys[sel[0] - 1] + 0.48,
                       line=dict(color="#111", width=3), fillcolor="rgba(0,0,0,0)"))
    fig = heat_base(z, hov, ys, cells, texts, colors, shapes, rows, pr, clickable=True)
    fig.update_layout(height=420)
    return fig


@st.cache_resource(show_spinner=False, max_entries=200)  # 같은 설정의 그림은 다시 만들지 않음
def home_routes(_D, sel, n=8):
    D = _D
    pr = D["pairs"]
    s = home_cell(pr, *sel).sort_values("obs_c", ascending=False, kind="stable").head(n).iloc[::-1]
    lab = [f"{en(a)} → {en(b)}" for a, b in zip(s.source_market, s.target_market)]
    ex = ["<br>e.g. " + e.replace(" | ", "<br>e.g. ") if e else "" for e in s.home_ex]
    fig = go.Figure()
    fig.add_bar(y=lab, x=s.home_c, orientation="h", name="First-hit songs", marker_color=HOME_COLOR, hoverinfo="text",
                hovertext=[f"{l}<br>{h} of {o} songs hit first in {en(a)}{e}" for l, h, o, a, e in zip(lab, s.home_c, s.obs_c, s.source_market, ex)])
    fig.add_bar(y=lab, x=s.pass_c, orientation="h", name="Passing-through hits", marker_color="#C3CCD3", hoverinfo="text",
                hovertext=[f"{l}<br>{p} songs started elsewhere" for l, p in zip(lab, s.pass_c)])
    fig.update_layout(barmode="stack", height=330, margin=dict(t=30, l=10), dragmode=False,
                      xaxis=dict(title="Songs that crossed", fixedrange=True), yaxis=dict(title="", fixedrange=True, automargin=True),
                      title=dict(text=f"<b>{list(home_rows(pr))[sel[0] - 1]} · migrants: {MIGRATION_LEVELS_EN[sel[1] - 1]}</b> — busiest routes", font=dict(size=14), x=0),
                      legend=dict(orientation="h", y=-0.2, x=0))
    return fig


# 공용어가 다른 나라쌍만: 거리별로 이주민 수에 따라 '예상의 몇 배'가 어떻게 바뀌나 (히트맵과 같은 값)
def home_line_values(pr, mode):
    rows = list(home_rows(pr).values())[1:4]
    return np.array([[pr[r & (pr.migration_quintile == c)][mode].sum() / pr[r & (pr.migration_quintile == c)]["exp_" + mode].sum() for r in rows] for c in range(1, 6)])


@st.cache_resource(show_spinner=False)
def home_lines(_D):
    pr = _D["pairs"]
    fig = make_subplots(rows=1, cols=2, shared_yaxes=True, horizontal_spacing=0.04, subplot_titles=["<b>All songs</b>", "<b>First-hit songs</b>"])
    for col, mode in [(1, "obs_c"), (2, "home_c")]:
        v = home_line_values(pr, mode)
        for i, (nm, c) in enumerate(DIST_COLORS.items()):
            fig.add_scatter(x=list(range(1, 6)), y=v[:, i], mode="lines+markers", name=nm, legendgroup=nm, showlegend=col == 1,
                            line=dict(color=c, width=3), marker=dict(size=8, color=c), hovertemplate=nm + " · %{y:.2f}× expected<extra></extra>", row=1, col=col)
        fig.add_hline(y=1, line_dash="dot", line_color="#888", row=1, col=col)
    fig.update_yaxes(type="log", range=list(np.log10([0.08, 2.5])), tickvals=[0.125, 0.25, 0.5, 1, 2], ticktext=["⅛×", "¼×", "½×", "1×", "2×"], fixedrange=True)
    fig.update_yaxes(title="Songs vs expected", row=1, col=1)
    fig.update_xaxes(tickvals=list(range(1, 6)), ticktext=MIGRATION_LEVELS_EN, title="Migrants →", fixedrange=True)
    fig.update_layout(height=330, margin=dict(t=40, l=10), legend=dict(orientation="h", x=0, y=-0.3, title=dict(text="Different language · ")))
    return fig


def home_result(pr, mode):
    v = home_line_values(pr, mode); name = {v_: k for k, v_ in HOME_MODES.items()}[mode].lower()
    return f"Different language, far apart: {name} go from {v[0, 2]:.2f}× to {v[4, 2]:.2f}× expected as migrants increase."


def grid_result(pr, split):
    rows = grid_rows(pr, split); q = pr.migration_quintile
    pick = list(rows) if split in ("none", "lang") else ["Far · different language"]
    m = lambda r, c: pr.observed_expected_ratio[r & (q == c)].median()
    return " · ".join(f"{nm}: {m(rows[nm], 1):.1f}× → {m(rows[nm], 5):.1f}×" for nm in pick) + " (very few → very many migrants)"


# ---- 클릭 처리: 새로 고른 점만 반영한다 (선택은 다시 그려도 남아 있으므로) ---------------------------
def new_click(event, key):
    pts = (event or {}).get("selection", {}).get("points", []) if event else []
    cd = pts[0].get("customdata") if pts else None
    if isinstance(cd, list):
        cd = cd[0] if cd else None
    last = st.session_state.get(key)
    st.session_state[key] = cd
    return cd if cd is not None and cd != last else None


def render_data2():
    D = load()
    muted = lambda t: st.markdown(f"<p style='color:#6c757d;'>{t}</p>", unsafe_allow_html=True)
    st.markdown("## Data 2 · Where does a song go next?")
    st.markdown(f"#### To countries with <span style='color:{RING_MIGRANT}'>many migrants</span>, or countries that "
                f"<span style='color:{LANG_COLORS[1]}'>speak the same language</span>?", unsafe_allow_html=True)
    muted("Data: Spotify daily national charts 2017–2022 · 70 countries · migrant numbers are estimates per country pair · "
          "A song moves A → B = it charted in A, then later charted in B for the first time.")

    # ①
    st.divider()
    st.markdown("### ① Where does this song go?")
    j = D["journeys"]
    more = list(dict.fromkeys(j.title[j.role == "more"]))
    first_country = j.drop_duplicates("title").set_index("title").country
    labels = {JOURNEY_HOOK: f"{JOURNEY_HOOK} (Colombia)", JOURNEY_END: f"{JOURNEY_END} (US)", **{t: f"{t} ({en(first_country[t])})" for t in more}}
    c1, c2, c3 = st.columns([5, 4, 3])
    song = c1.selectbox("Song (first two picked by us · the rest: 20 random of 331)", list(labels), format_func=labels.get, key="journey_song")
    c2.markdown("Outlines")
    show = [v for lab, v in [("Top migrant partners", "migrant"), ("Same-language countries", "lang")]
            if c2.checkbox(lab, value=(v == "migrant"), key=f"journey_show_{v}")]
    k = c3.slider("Migrant partners", 3, 10, 5, key="journey_k")
    st.markdown(journey_summary(D, song, k), unsafe_allow_html=True)
    m1, m2 = st.columns([8, 4])
    m1.plotly_chart(journey_map(D, song, k, tuple(show)), width="stretch", key="journey_map")
    m2.plotly_chart(journey_steps(D, song, k), width="stretch", key="journey_steps")

    # ②
    st.divider()
    st.markdown("### ② Do songs follow migrant routes?")
    n = st.columns(3)[0].slider("Routes", 10, 60, D2_CIRCLE_N, step=5, key="circle_n")
    ev = st.plotly_chart(circles(D, n), width="content", key="net_circles", on_select="rerun", selection_mode="points")
    muted("Zoom in: pick a country to compare its own top migrant routes and song routes.")
    codes, lab = market_choices(D["lookup"])
    clicked = new_click(ev, "_circles_last")
    if clicked in lab:
        st.session_state["net_focus"] = clicked
    st.session_state.setdefault("net_focus", "MX")
    f1, f2, f3 = st.columns([4, 3, 5])
    focus = f1.selectbox("Country (or click a dot)", [D2_ALL] + codes, format_func=lambda c: "All countries" if c == D2_ALL else lab[c], key="net_focus")
    fk = f2.slider("Routes", 3, 10, D2_FOCUS_N, key="focus_n")
    f3.markdown(net_title(D, focus, fk), unsafe_allow_html=True)
    st.plotly_chart(network(D, focus, fk), width="stretch", key="net_map")

    # ③
    st.divider()
    st.markdown("### ③ More migrants, more songs?")
    st.markdown("**Songs vs expected** = songs that crossed ÷ songs expected from how many songs the start country sends out and the destination takes in. "
                "<span style='color:#2166AC'><b>½×</b> half of expected</span> · <b>1×</b> as expected · <span style='color:#B2182B'><b>2×</b> twice expected</span>",
                unsafe_allow_html=True)
    split = st.radio("Split", list(GRID_SPLITS), horizontal=True, key="grid_split", label_visibility="collapsed")
    st.plotly_chart(grid_figure(D, GRID_SPLITS[split]), width="stretch", key="grid_plot")
    st.markdown(f"**{grid_result(D['pairs'], GRID_SPLITS[split])}**")

    # ④
    st.divider()
    st.markdown("### ④ Do migrant routes carry songs that hit first in the start country?")
    mode = st.radio("Songs", list(HOME_MODES), horizontal=True, key="home_mode", label_visibility="collapsed")
    muted(HOME_DEF[HOME_MODES[mode]])
    st.session_state.setdefault("home_sel", (2, 5))
    # 방금 누른 칸은 그림을 그리기 전에 읽는다 (다시 한 번 그릴 필요가 없어 빠름)
    clicked = new_click(st.session_state.get("home_plot"), "_home_last")
    if isinstance(clicked, str) and "|" in clicked:
        st.session_state["home_sel"] = tuple(int(x) for x in clicked.split("|"))
    st.plotly_chart(home_figure(D, HOME_MODES[mode], st.session_state["home_sel"]), width="stretch", key="home_plot",
                    on_select="rerun", selection_mode="points")
    st.markdown(f"**{home_result(D['pairs'], HOME_MODES[mode])}**")
    st.plotly_chart(home_lines(D), width="stretch", key="home_lines")
    st.plotly_chart(home_routes(D, st.session_state["home_sel"]), width="stretch", key="home_routes")
    with st.expander("Definitions"):
        st.markdown("If migrants carry songs, the routes they use should carry more first-hit songs.\n\n"
                    "Each cell = songs that crossed between its country pairs ÷ songs expected from how many songs each country sends and receives (as in ③). "
                    "Faded cells have fewer than 30 songs.\n\n"
                    "Checks for first-hit songs, different languages: comparing within the same start country and distance band, "
                    "61 of 86 comparisons point the same way. Resampling countries, the rise holds at mid distance (99.8% of samples) and near (97%), not far apart.\n\n"
                    "Counts drop entries from each chart's first day (countries whose charts started late) and from 1 Jan 2017.")
        fe_path = ROOT / "data2" / "fe_results.csv"
        if fe_path.exists():
            fe = pd.read_csv(fe_path).set_index(["songs", "distance"])
            cell = lambda y, d: f"{fe.loc[(y, d), 'times']:.2f}× ({fe.loc[(y, d), 'low']:.2f}–{fe.loc[(y, d), 'high']:.2f})"
            st.markdown("Another check: a model that also takes out each start and destination country's own level. "
                        "Songs that cross when there are 10× more migrants (95% range):")
            st.table(pd.DataFrame({"Different language": ["Near", "Mid", "Far"], "All songs": [cell("obs_c", d) for d in ["Near", "Mid", "Far"]],
                                   "First-hit songs": [cell("home_c", d) for d in ["Near", "Mid", "Far"]]}).set_index("Different language"))
            st.markdown("Same direction as the heatmap: first-hit songs drop only far apart. The ranges may be too narrow because one country appears in many pairs.")

    st.divider()
    st.info("**Language sets the routes songs travel. Where languages differ, more migrants means more first-hit songs cross over, "
            "but only between nearby countries; far apart, the rise comes from passing-through hits.**")
    muted("These are patterns that move together, not proof that migrants spread songs. The result holds after removing countries whose charts started late.")
