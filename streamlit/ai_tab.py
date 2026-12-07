"""AI 탭: R Shiny(app.R)의 AI 탭과 같은 문구 (윤리 문구, AI가 한 일/우리가 한 일, 성찰, 기여).
app.R의 output$ai_table / ai_reflection / ai_contribution을 고치면 여기도 같이 고친다.
"""
import pandas as pd
import streamlit as st

TEAM_MEMBERS = ['Juwon Lee', 'Jiwon Hyung', 'Seungyeon Yoo', 'Moona Cho', 'Kamelia Daddi']

ETHICS = ('We understand the rules on data and AI use for this project, including following the license and privacy rules of every dataset we used, understanding all of our code, and knowing that presenting AI output as our own work may be academic misconduct. We certify that we have followed all of them. Any violation is our responsibility, and we agree to receive an F in this course if we have not.')

TEAM_NOTE = ('The app was developed collaboratively through continuous team feedback and revision. During the second feedback stage, we discussed ideas in real-time meetings, divided the agreed changes among team members, and reviewed the updated results together.')

AI_TABLE = [{'Tab': 'PCA',
  'What AI did': "AI helped analyse the app's loading time and wrote the code to cache the PCA model, compute distances for all K values at once, "
                 'store catalogue pixels as bytes, precompute the team photo results, and debounce the K slider.',
  'What we did': 'We found that the PCA model was rebuilt from all 2,000 images at every launch and that distances were recomputed whenever K '
                 'changed. We checked why ranking by squared distances keeps the same Top 5 and why the faster total-variance formula gives the same '
                 'result, kept the original random seed so the model stays reproducible, and made the cached model refresh automatically when the '
                 'images change.'},
 {'Tab': 'Data 1 · Stay or Spread',
  'What AI did': 'AI implemented code for data preprocessing, PCA, regression analysis, and predictive modelling, and reorganised the Data 1 results '
                 'around three research questions. It also implemented visualisations, including audio feature PCA scatter plots, and wrote scripts '
                 'to integrate the analysis results into the app.',
  'What we did': 'We formulated research questions on songs’ entry into country charts, international diffusion, and audio features, selected '
                 'datasets, defined diffusion events, and designed statistical analysis methods. We also analysed the audio dataset, selected '
                 'appropriate visualisations, derived key insights, and refined the app’s UI design.'},
 {'Tab': 'Data 2 · Migration & Language',
  'What AI did': 'AI implemented the four Data 2 scenes: the one-song map with migrant and same-language outlines, the two route circles with '
                 'numbered overlapping routes and the chance baseline, the migrant-level heatmap that splits by language and distance, and the '
                 'clickable heatmap with buttons that separate songs that hit first in the start country from hits passing through. It also wrote '
                 'the build script for these counts and ran the robustness checks we asked for.',
  'What we did': 'We questioned the first result, checked whether the yearly rise was caused by markets without charts, and added shared official '
                 'language as a control. We kept only the views that answer the question, asked for a chance baseline wherever routes overlap, and '
                 'noticed that the rise in the third scene came mostly from global hits passing through, which led to the final scene. We then '
                 'tested the result by removing influential countries and resampling start countries, stated the conclusion only where it held, and '
                 'interpreted all results as associations, not causal effects.'}]

# 팀원별 성찰 (Shiny에서는 한 칸 안에 이어서 보임)
REFLECTION = {'Juwon Lee': 'For Data 2, I used AI to implement the figures, but I decided what each figure had to show about songs and migrants, and I checked '
              'every result before using it. For each figure, I asked what a viewer should conclude and kept only the views that answered our '
              'question. When comparing migrant routes with song routes, I did not rely on the shapes of the two circles; I asked how many routes '
              'would overlap by chance and showed that the observed overlap was about five times higher. When the third and final scenes gave '
              'different patterns for distant countries, I traced the difference to global hits passing through, and separated these from songs that '
              'first became popular in the start country.\n'
              '\n'
              'I then tested the result by removing the most influential country, resampling the start countries and comparing countries within the '
              'same source, and stated the conclusion only for the distances where it held. Through this process, I learned that AI makes it easy to '
              'produce convincing figures, so the analyst has to define what each number counts and test whether the pattern could arise by chance.',
 'Jiwon Hyung': 'AI helped me implement the Data 1 EDA and research findings in R Shiny. I used it to write visualisation code and fix errors, but I '
                'had to decide which graphs to show and what to emphasise. Including every explanation and graph suggested by AI made the main '
                'message harder to follow, so I revised the pages several times to focus on the research questions.\n'
                '\n'
                'Through this process, I learned that presenting results clearly and accurately is just as important as creating graphs. Even with '
                'the same data, interpretations can change depending on the observation period and how each measure is defined. Rather than '
                'accepting AI explanations as they were, I needed to check the calculations and results. I learned to use AI as a tool for '
                'implementation while taking responsibility for understanding and interpreting the analysis myself.',
 'Seungyeon Yoo': 'AI was helpful in developing our application, especially for data preprocessing, PCA, regression analysis, predictive modelling, '
                  'and data visualisation. However, we had to carefully review whether the analysis methods and visualisations generated by AI were '
                  'appropriate for our research questions.\n'
                  '\n'
                  'For Data 1, we formulated our own research questions, selected datasets, designed statistical analysis methods, and interpreted '
                  'the results. While analysing high-dimensional audio features, I learned that variables that explain a large proportion of '
                  'variance do not necessarily explain a song’s popularity or international diffusion. I also learned that statistically significant '
                  'relationships do not always lead to better predictive performance.\n'
                  '\n'
                  'Through this project, I realised that meaningful analysis requires more than implementing code or finding significant results. '
                  'Choosing appropriate analytical methods, interpreting unexpected findings, and connecting different analyses into a coherent '
                  'storyline are equally important. Ultimately, I learned to use AI as a supporting tool while maintaining independent analytical '
                  'judgement and critically evaluating its outputs.',
 'Moona Cho': 'Our first question was whether songs that stay longer on a chart reach more countries. In Project 2, we compared only the number of '
              'countries without considering other variables, and we were told that the answer was too obvious. To address this feedback, we '
              'introduced confounding variables: first-day streams, first market, artist history, and label. We then found that the association '
              'between the number of days on the chart and spread to other countries was much weaker than it first looked.\n'
              '\n'
              'I became curious about the underdogs, songs in the bottom 25% of streams, so I looked at them, and the result showed that they '
              'reached other countries 2.4 times more often. I was ready to use it, but it felt wrong that songs with few streams reached other '
              'countries so much more often. Based on our earlier experience, I started to wonder whether this result also had confounders. I first '
              'suspected that the group was simply small, and then realised that AI had not controlled for confounding variables, so the comparison '
              'was not fair.\n'
              '\n'
              'AI is not always right, so even an impressive result needs to be checked against the data and what we learned in class. I also '
              'noticed that AI often used vague expressions, such as songs that were "already big", and I asked what they meant. Turning such '
              'expressions into plain wording that other people can understand is an important part of the work.',
 'Kamelia Daddi': 'When reviewing our R Shiny application, I noticed long loading times and wanted to understand their causes. Analysing the code '
                  'step by step with the help of AI, I found that the PCA model was rebuilt from all 2,000 images at every launch and that distances '
                  'were recomputed whenever K changed. I introduced model caching, computed distances for all K at once, and stored catalogue pixels '
                  'as bytes (approximately 8 MB instead of 65 MB).\n'
                  '\n'
                  'AI was most useful to me as a learning tool, but I did not accept its suggestions without questioning them. For example, I '
                  'examined why ranking shoes by squared distances preserves the same Top 5 and why the new formula for total variance is '
                  'mathematically equivalent to the original one. I also retained the original random seed to support reproducibility. This '
                  'experience taught me that computational efficiency should not come at the expense of statistical validity, and that effective '
                  'programming requires understanding both the mathematics and the tools. It also reinforced the importance of critically evaluating '
                  'AI-generated solutions rather than simply trusting them.'}

CONTRIBUTION = {'Juwon Lee': 'Designed and led Data 2, from finding the data to setting the overall storyline. Found and combined the migration and '
              'official-language datasets with the chart data, and shaped the question of whether songs follow migrant routes into the story the '
              'four scenes tell. Defined the country-pair unit and a songs-versus-expected measure that accounts for market size, and added shared '
              "official language and distance as controls. Built the four scenes from one song's journey to route-level heatmaps, and set chance "
              'baselines wherever migrant and song routes overlap. Found that the apparent rise with migration came mostly from global hits passing '
              'through, and separated these from songs that first became popular in the start country. Tested the findings by removing influential '
              'countries, resampling start countries and comparing countries within the same source, and stated conclusions only where they held.',
 'Jiwon Hyung': 'Developed the EDA and Research Findings pages for Data 1. Restructured the EDA into three stages (Data Check, Starting Conditions, '
                'and Research Design) so that the data exploration leads naturally into RQ1–3. Selected the key visualizations and clarified the '
                "first-week inputs, later outcomes, and differences between samples. Created visual explanations of the study's limitations and the "
                'transition to Data 2.',
 'Seungyeon Yoo': 'Conducted high-dimensional audio feature analysis in Data 1. Selected the audio dataset, designed the data matching and analysis '
                  'approach, and chose statistical methods and visualisations. Reviewed and interpreted PCA, regression and predictive modelling '
                  'results. Refined the app layout, organised the storyline, and wrote the presentation script.',
 'Moona Cho': 'Refined the chart-persistence and country-diffusion research questions. Reviewed comparisons with controls for first-day streams, '
              'first market, artist history and label; investigated the low-stream subgroup; and checked confounding and the wording used to '
              'interpret results.',
 'Kamelia Daddi': 'Improved the computational performance of the R Shiny app. Identified two bottlenecks: the PCA model was rebuilt from all 2,000 '
                  'catalogue images at every launch, and distances were recomputed whenever K changed. Cached the PCA model and preprocessed pixels '
                  'with saveRDS() and readRDS(), refreshed automatically through MD5 checksums, and kept the original random seed for '
                  'reproducibility. Reorganised the distance calculation with cumulative sums over the principal components so that distances for '
                  'all K from 1 to 100 are computed at once, reduced catalogue pixel storage from about 65 MB to 8 MB, and precomputed the team '
                  'photo results at start-up. Added slider debouncing and plot caching to avoid unnecessary computation and rendering, while '
                  'preserving the original methodology and functionality.'}


def render_ai():
    st.markdown("## AI disclosure and reflection")
    st.markdown("### Ethics statement")
    st.write(ETHICS)
    st.markdown("**Signed:** " + ", ".join(TEAM_MEMBERS))
    st.markdown("### What AI did and what we did")
    st.table(pd.DataFrame(AI_TABLE).set_index("Tab"))
    st.markdown("### Reflection")
    st.write(TEAM_NOTE)
    st.table(pd.DataFrame({"Member": TEAM_MEMBERS, "Reflection": [REFLECTION.get(m, "").replace("\n\n", " ") for m in TEAM_MEMBERS]}).set_index("Member"))
    st.markdown("### Contribution")
    st.table(pd.DataFrame({"Member": TEAM_MEMBERS, "Contribution": [CONTRIBUTION.get(m, "") for m in TEAM_MEMBERS]}).set_index("Member"))
