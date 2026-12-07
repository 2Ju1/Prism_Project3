"""PRISM Streamlit 앱: R Shiny 앱(shiny/app.R)과 같은 네 탭을 보여 준다.

PCA (pca_tab.py) · Data 1 (data1_tab.py) · Data 2 (data2_tab.py) · AI (ai_tab.py)
Shiny 쪽 결과를 Streamlit용으로 내보내는 코드: build/export_pca_for_streamlit.R, build/export_data1_for_streamlit.R
"""
import streamlit as st

st.set_page_config(page_title="PRISM", page_icon="🎵", layout="wide")

from pca_tab import render_pca  # noqa: E402  PCA: Shoe Search · Explain PCA · Our Shoes
from data1_tab import render_data1  # noqa: E402  Data 1: EDA · RQ1–3 · Audio · Findings
from data2_tab import render_data2  # noqa: E402  Data 2: 곡은 어느 나라로 넘어갈까?
from ai_tab import render_ai  # noqa: E402  AI 사용 내역·성찰·기여

st.title("PRISM")

# 탭마다 st.fragment로 감싸면, 한 탭에서 무언가를 누를 때 그 탭만 다시 그린다 (네 탭을 다 다시 그리지 않음).
tab_shoe, tab1, tab2, tab_ai = st.tabs(["PCA", "Data 1 · Stay or Spread", "Data 2 · Migration & Language", "AI"])
with tab_shoe:
    st.fragment(render_pca)()
with tab1:
    st.fragment(render_data1)()
with tab2:
    st.fragment(render_data2)()
with tab_ai:
    render_ai()
