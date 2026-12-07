"""PCA 탭: R Shiny(app.R)의 Shoe Search · Explain PCA · Our Shoes를 그대로 옮긴 것.

PCA 모델은 Shiny가 만든 것(shiny/cache/pca_model.rds)을 build/export_pca_for_streamlit.R로
pca_cache/에 내보내 읽는다. 그래서 두 앱의 평균 신발, 주성분, 점수, Top 5, 정확도가 같다.
"""
from pathlib import Path

import numpy as np
import pandas as pd
import plotly.graph_objects as go
import streamlit as st
from PIL import Image, ImageOps

CACHE = Path(__file__).resolve().parent / "pca_cache"
MAX_PCS = 100
DEFAULT_K = 42
CATEGORIES = ["Boots", "Sandals", "Shoes", "Slippers"]
CAT_COLORS = {"Boots": "#F8766D", "Sandals": "#7CAE00", "Shoes": "#00BFC4", "Slippers": "#C77CFF"}


def _f64(name, shape=None):
    x = np.fromfile(CACHE / name, dtype="<f8")
    return x.reshape(shape) if shape else x


@st.cache_resource(show_spinner="Loading the PCA model...")
def load_model():
    meta = pd.read_csv(CACHE / "metadata.csv")
    n = len(meta)
    m = {
        "meta": meta,
        "mean": _f64("mean.f64"),
        "rotation": _f64("rotation.f64", (4096, MAX_PCS)),
        "scores": _f64("scores.f64", (n, MAX_PCS)),
        "explained": _f64("explained.f64"),
        "pixels": np.fromfile(CACHE / "pixels.u8", dtype=np.uint8).reshape(n, 4096),
        "loo": pd.read_csv(CACHE / "catalog_loo_accuracy.csv"),
    }

    def photos(name):
        files = (CACHE / f"{name}.txt").read_text().split()
        px = np.fromfile(CACHE / f"{name}.u8", dtype=np.uint8).reshape(len(files), 4096).astype(float)
        return files, px

    m["selfcheck_files"], m["selfcheck_px"] = photos("selfcheck")
    m["selfcheck_labels"] = pd.read_csv(CACHE / "selfcheck_labels.csv")
    files, px = photos("our_shoes")
    bits = [Path(f).stem.split("_") for f in files]
    m["our"] = pd.DataFrame({"file": files, "member": [b[0] for b in bits],
                             "category": [b[1] if len(b) >= 2 and b[1] in CATEGORIES else None for b in bits]})
    m["our_px"] = px
    # 팀 사진: 앱 시작 때 한 번만 모든 K의 거리·예측을 계산한다 (Shiny와 같음)
    m["our_pc"] = [photo_cum(m, x) for x in px]
    m["our_pred"] = [predict_all_k(m, pc) for pc in m["our_pc"]]
    lab = m["our"].category.notna().to_numpy()
    if lab.any():
        correct = np.array([[p[k] == c for k in range(MAX_PCS)] for p, c, l in zip(m["our_pred"], m["our"].category, lab) if l])
        m["team_acc"] = pd.DataFrame({"K": np.arange(1, MAX_PCS + 1), "Correct": correct.sum(0), "Total": lab.sum(),
                                      "Accuracy": correct.sum(0) / lab.sum()})
    else:
        m["team_acc"] = None
    return m


def read_upload(file):
    """업로드 사진: 64 x 64 흑백 (Shiny의 read_shoe와 같은 순서: 크기 → 흑백)."""
    img = Image.open(file).convert("RGB").resize((64, 64), Image.LANCZOS).convert("L")
    return np.asarray(img, dtype=float).reshape(-1)


def query_scores(m, x, k=MAX_PCS):
    return (x - m["mean"]) @ m["rotation"][:, :k]


def reconstruct(m, x, k):
    return m["mean"] + m["rotation"][:, :k] @ query_scores(m, x, k)


def photo_cum(m, x, exclude_row=None):
    """모든 K의 제곱 거리를 한 번에: K번째 열 = PC 1~K의 제곱 차이 합."""
    z = query_scores(m, x)
    cum = np.cumsum((m["scores"] - z) ** 2, axis=1)
    if exclude_row is not None:
        cum[exclude_row, :] = np.inf
    return {"z": z, "cum": cum}


def vote_top5(top_categories):
    counts = pd.Series(top_categories).value_counts().reindex(CATEGORIES, fill_value=0)
    tied = set(counts.index[counts == counts.max()])
    # 동률이면 동률 중 가장 가까운 사진의 카테고리
    return counts, next(c for c in top_categories if c in tied)


def predict_all_k(m, pc):
    cats = m["meta"].category.to_numpy()
    return [vote_top5(list(cats[np.argsort(pc["cum"][:, k], kind="stable")[:5]]))[1] for k in range(MAX_PCS)]


def match_at_k(m, pc, k, true_label=None):
    d2 = pc["cum"][:, k - 1]
    rows = np.argsort(d2, kind="stable")[:5]
    top = m["meta"].iloc[rows][["id", "category"]].reset_index(drop=True)
    top["distance"] = np.sqrt(d2[rows])
    votes, pred = vote_top5(list(top.category))
    correct = None if not true_label else pred == true_label
    return {"top": top, "rows": rows, "votes": votes, "prediction": pred, "correct": correct}


def shoe_img(x, signed=False, border=None):
    z = np.asarray(x, dtype=float).reshape(64, 64)
    if signed:
        lim = np.max(np.abs(z)) or 1.0
        z = (np.clip(z / lim, -1, 1) + 1) / 2 * 255
    img = Image.fromarray(np.clip(z, 0, 255).astype(np.uint8), mode="L").resize((192, 192), Image.NEAREST).convert("RGB")
    return ImageOps.expand(img, border=6, fill=border) if border else ImageOps.expand(img, border=1, fill="#333")


def cat_pixels(m, row):
    return m["pixels"][row].astype(float)


def _sync(src):
    v = st.session_state[src]
    for key in ("K", "K_explain", "K_our"):
        st.session_state[key] = v


def k_slider(key):
    if key not in st.session_state:
        st.session_state[key] = st.session_state.get("K", DEFAULT_K)
    return st.slider("Number of PCs (K)", 1, MAX_PCS, key=key, on_change=_sync, args=(key,))


def image_row(items):
    cols = st.columns(len(items))
    for col, (img, cap) in zip(cols, items):
        col.image(img, caption=cap, width="stretch")


def score_map(m, q):
    fig = go.Figure()
    for c in CATEGORIES:
        s = m["meta"].category.eq(c).to_numpy()
        fig.add_scatter(x=m["scores"][s, 0], y=m["scores"][s, 1], mode="markers", name=c,
                        marker=dict(size=5, color=CAT_COLORS[c], opacity=0.55), hoverinfo="skip")
    fig.add_scatter(x=[q[0]], y=[q[1]], mode="markers", name="Selected photo",
                    marker=dict(symbol="star", size=18, color="black"))
    fig.update_layout(height=520, margin=dict(t=10), xaxis_title=f"PC1 ({100 * m['explained'][0]:.1f}%)",
                      yaxis_title=f"PC2 ({100 * m['explained'][1]:.1f}%)")
    return fig


def render_pca():
    m = load_model()
    meta = m["meta"]
    if "K" not in st.session_state:
        st.session_state["K"] = DEFAULT_K
    t_search, t_explain, t_our = st.tabs(["Shoe Search", "Explain PCA", "Our Shoes"])

    # ---- Shoe Search ---------------------------------------------------------
    with t_search:
        st.markdown("## Find a similar shoe")
        st.write("Choose a photo. Distances use its first K principal-component scores.")
        left, right = st.columns([1, 3])
        with left:
            src = st.radio("Photo source", ["Catalogue", "Self-check", "Upload"], key="src")
            info = None
            if src == "Catalogue":
                cid = int(st.number_input("Catalogue id", 1, 2000, 1, key="cat_id"))
                row = int(np.flatnonzero(meta.id.to_numpy() == cid)[0])
                info = dict(x=cat_pixels(m, row), row=row, label=meta.category[row], name=f"Catalogue {cid:04d}")
            elif src == "Self-check":
                f = st.selectbox("Self-check photo", m["selfcheck_files"], key="sc_file")
                i = m["selfcheck_files"].index(f)
                lab = m["selfcheck_labels"].set_index("photo").category.get(f)
                info = dict(x=m["selfcheck_px"][i], row=None, label=lab, name=f)
            else:
                up = st.file_uploader("Upload JPG or PNG", type=["jpg", "jpeg", "png"], key="photo")
                lab = st.selectbox("Actual category (optional)", ["Unknown"] + CATEGORIES, key="upload_label")
                if up is not None:
                    info = dict(x=read_upload(up), row=None, label=None if lab == "Unknown" else lab, name=up.name)
            k = k_slider("K")
        with right:
            if info is None:
                st.markdown("### Please select a JPG or PNG image.")
            else:
                pc = photo_cum(m, info["x"], info["row"])
                r = match_at_k(m, pc, k, info["label"])
                status = ("Actual category is unknown" if r["correct"] is None else
                          "Correct prediction" if r["correct"] else f"Incorrect - actual: {info['label']}")
                st.markdown(f"### {info['name']} | Prediction: {r['prediction']} | {status}")
                st.markdown("### Photo, average, reconstruction, and best match")
                b = r["rows"][0]
                image_row([(shoe_img(info["x"]), "Selected photo"), (shoe_img(m["mean"]), "Average shoe"),
                           (shoe_img(reconstruct(m, info["x"], k)), f"Rebuilt (K={k})"),
                           (shoe_img(cat_pixels(m, b)), f"Best: {meta.id[b]:04d} ({meta.category[b]})")])
                st.markdown("### Top 5 shoe images")
                image_row([(shoe_img(cat_pixels(m, row)), f"Rank {i + 1}: {meta.id[row]:04d} · {meta.category[row]} · Distance: {d:.3f}")
                           for i, (row, d) in enumerate(zip(r["rows"], r["top"].distance))])
                c1, c2 = st.columns(2)
                with c1:
                    st.markdown("### Top 5 details")
                    t = r["top"].copy(); t.insert(0, "Rank", range(1, 6)); t["distance"] = t.distance.round(3)
                    st.dataframe(t, hide_index=True, width="stretch")
                with c2:
                    st.markdown("### Category votes")
                    st.dataframe(pd.DataFrame({"Category": CATEGORIES, "Votes": r["votes"].to_numpy(),
                                               "Selected": ["Predicted category" if c == r["prediction"] else "" for c in CATEGORIES]}),
                                 hide_index=True, width="stretch")
                tied = r["votes"][r["votes"] == r["votes"].max()]
                if len(tied) > 1:
                    st.write(f"Tie: {', '.join(tied.index)} each received {tied.max()} votes. {r['prediction']} was selected "
                             "because its closest photo ranks highest among the tied categories.")

    # ---- Explain PCA ----------------------------------------------------------
    with t_explain:
        st.markdown("## How PCA finds the closest shoe")
        st.write("This tab uses the photo and K selected in Shoe Search.")
        if info is None:
            st.info("Choose a photo in Shoe Search first.")
        else:
            k = st.session_state["K"]
            c1, c2 = st.columns(2)
            with c1:
                st.markdown("### Step 1. Average shoe"); st.write("Pixel-wise mean of all 2,000 images.")
                st.image(shoe_img(m["mean"]), caption="Mean of 2,000 images", width=300)
            with c2:
                st.markdown("### Step 2. Photo minus average"); st.write("Dark and light shades are deviations in opposite directions.")
                st.image(shoe_img(info["x"] - m["mean"], signed=True), caption="Selected - average", width=300)
            st.markdown("### Step 3. PC1-PC2 score map"); st.write("The selected photo is the black star.")
            st.plotly_chart(score_map(m, query_scores(m, info["x"], 2)), width="stretch")
            st.markdown("### Step 4. Eigenshoes")
            n_eig = st.slider("Number to display", 2, 12, 6, key="n_eigenshoes")
            for start in range(0, n_eig, 4):
                image_row([(shoe_img(m["rotation"][:, i], signed=True), f"PC{i + 1} ({100 * m['explained'][i]:.2f}%)")
                           for i in range(start, min(start + 4, n_eig))] + [(Image.new("RGB", (1, 1), "white"), "")] * (4 - min(4, n_eig - start)))
            st.markdown("### Step 5. First K scores")
            z = query_scores(m, info["x"], k)
            fig = go.Figure(go.Bar(x=np.arange(1, k + 1), y=z, marker_color=np.where(z >= 0, "#00BFC4", "#F8766D")))
            fig.add_hline(y=0, line_color="black")
            fig.update_layout(height=360, margin=dict(t=10), xaxis_title="Principal component", yaxis_title="Score")
            st.plotly_chart(fig, width="stretch")
            st.markdown("### Step 6. Rebuild with several K values")
            ks = sorted({1, 10, 25, DEFAULT_K, 70, 100, k})
            items = [(shoe_img(info["x"]), "Original")] + [(shoe_img(reconstruct(m, info["x"], kk)), f"K={kk}") for kk in ks]
            for start in range(0, len(items), 4):
                chunk = items[start:start + 4]
                image_row(chunk + [(Image.new("RGB", (1, 1), "white"), "")] * (4 - len(chunk)))
            st.markdown("### Step 7. Cumulative explained variance across all 2,000 catalogue images")
            k = k_slider("K_explain")
            cum = np.cumsum(m["explained"])
            st.write(f"K = {k}: cumulative explained variance = {100 * cum[k - 1]:.2f}%")
            fig = go.Figure(go.Scatter(x=np.arange(1, MAX_PCS + 1), y=cum, mode="lines", line=dict(color="#3478A5", width=2)))
            fig.add_vline(x=k, line_dash="dash", line_color="#B64B24")
            fig.add_hline(y=cum[k - 1], line_dash="dot", line_color="#B64B24")
            fig.add_scatter(x=[k], y=[cum[k - 1]], mode="markers+text", marker=dict(color="#B64B24", size=10),
                            text=[f"K = {k} | {100 * cum[k - 1]:.2f}%"], textposition="top left" if k > 50 else "top right")
            fig.update_layout(height=360, showlegend=False, margin=dict(t=10), xaxis=dict(title="Number of principal components (K)", range=[1, MAX_PCS]),
                              yaxis=dict(title="Cumulative explained variance", range=[0, 1], tickformat=".0%"))
            st.plotly_chart(fig, width="stretch")

    # ---- Our Shoes ------------------------------------------------------------
    with t_our:
        st.markdown("## Can the model recognize our real shoes?")
        our = m["our"]
        c1, c2 = st.columns(2)
        with c1:
            labels = [f"{a} - {b}" for a, b in zip(our.member, our.category)]
            pick = st.selectbox("Choose a team photo", range(len(our)), format_func=lambda i: labels[i], key="our_file")
        with c2:
            k = k_slider("K_our")
        r = match_at_k(m, m["our_pc"][pick], k, our.category[pick])
        status = ("Filename has no recognized category." if r["correct"] is None else
                  "Correct prediction" if r["correct"] else f"Incorrect - actual: {our.category[pick]}")
        with c1:
            st.markdown(f"### Prediction: {r['prediction']} | {status}")
        st.markdown("### Photo, average, reconstruction, and best match")
        b = r["rows"][0]; x = m["our_px"][pick]
        image_row([(shoe_img(x), "Our shoe"), (shoe_img(m["mean"]), "Average shoe"), (shoe_img(reconstruct(m, x, k)), f"Rebuilt (K={k})"),
                   (shoe_img(cat_pixels(m, b)), f"Best: {meta.id[b]:04d} ({meta.category[b]})")])
        st.markdown("### Top 5")
        t = r["top"].copy(); t.insert(0, "Rank", range(1, 6)); t["distance"] = t.distance.round(3)
        st.dataframe(t, hide_index=True)
        st.markdown("### Team photo classification accuracy by K")
        st.write(f"Each point shows the percentage of our 12 labelled shoe photos classified correctly at that K. The grey line repeats the check "
                 f"on the 2,000 catalogue photos: each one is searched against the other 1,999. The dashed line marks the default K = {DEFAULT_K}.")
        d = m["team_acc"]
        if d is None:
            st.info("No labelled team photos yet.")
        else:
            dft = d[d.K == DEFAULT_K].iloc[0]; best = d.Accuracy.max(); loo = m["loo"]
            st.write(f"Across {dft.Total} team photos: K = {DEFAULT_K} classified {dft.Correct}/{dft.Total} correctly ({100 * dft.Accuracy:.1f}%). "
                     f"Highest accuracy: {100 * best:.1f}% at K = {', '.join(map(str, d.K[d.Accuracy == best]))}. "
                     f"Catalogue check (each of the 2,000 catalogue photos searched against the other 1,999): K = {DEFAULT_K} gives "
                     f"{100 * loo.Accuracy[DEFAULT_K - 1]:.1f}%, the highest is {100 * loo.Accuracy.max():.1f}% at K = {int(loo.K[loo.Accuracy.idxmax()])}.")
            fig = go.Figure()
            fig.add_scatter(x=d.K, y=d.Accuracy, mode="lines+markers", name=f"Our {dft.Total} team photos", line=dict(color="#3478A5"), marker=dict(size=5))
            fig.add_scatter(x=loo.K, y=loo.Accuracy, mode="lines", name="2,000 catalogue photos", line=dict(color="#7A8A99"))
            fig.add_vline(x=DEFAULT_K, line_dash="dash", line_color="#B64B24")
            fig.add_scatter(x=[DEFAULT_K], y=[dft.Accuracy], mode="markers", marker=dict(color="#B64B24", size=11), showlegend=False)
            fig.update_layout(height=360, margin=dict(t=30), legend=dict(orientation="h", y=1.12),
                              xaxis=dict(title="Number of principal components (K)", range=[1, MAX_PCS]),
                              yaxis=dict(title="Share classified correctly", range=[0, 1], tickformat=".0%"))
            st.plotly_chart(fig, width="stretch")
            st.caption(f"Dashed line and orange point: default K = {DEFAULT_K}")
        st.markdown("### All team shoe results")
        lab = our[our.category.notna()].index
        res = pd.DataFrame({"i": lab, "Photo": our.file[lab], "Actual": our.category[lab], "Predicted": [m["our_pred"][i][k - 1] for i in lab]})
        res["ok"] = res.Actual == res.Predicted
        st.markdown(f"#### Team Test Accuracy (K={k}): {res.ok.sum()}/{len(res)} correct ({100 * res.ok.mean():.1f}%)")
        st.write("Red = Incorrect | Green = Correct.")
        res = res.sort_values(["ok", "Photo"])
        items = [(shoe_img(m["our_px"][i], border="darkgreen" if ok else "firebrick"), f"{p}\n{a} -> {pr}")
                 for i, p, a, pr, ok in zip(res.i, res.Photo, res.Actual, res.Predicted, res.ok)]
        for start in range(0, len(items), 4):
            image_row(items[start:start + 4])
