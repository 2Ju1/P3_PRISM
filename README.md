# P3 · PRISM — 팀 공동 작업 폴더

R Shiny 앱과 Streamlit 앱을 실행·배포하는 데 필요한 파일만 모았습니다.
두 앱은 각자 폴더 안에서 혼자 돌아가도록 데이터를 따로 갖고 있습니다 (배포할 때 폴더 하나만 올리면 됨).

```
P3_PRISM/
├─ shiny/                 R Shiny 앱 (탭: PCA · Data 1 · Data 2 · AI)
│  ├─ app.R               앱 본체: PCA, Data 2, AI 탭 + Data 1 불러오기
│  ├─ data1_research.R    Data 1 연구 개요·EDA·기존 RQ·결과 그림 래퍼
│  ├─ data1_story.R       기존 RQ 1–3·음향 분석 (보존)
│  ├─ data1/              Data 1 결과 묶음 (data1_story.rds, data1_firstweek.rds)
│  ├─ analysis_data/      Data 2 결과 CSV (이주·언어·차트 겹침)
│  ├─ shoes/ shoes_meta.csv selfcheck/ our_shoes/   PCA(신발) 사진
│  └─ manifest.json       Posit Connect 배포용 (파일을 추가·삭제하면 다시 만들기)
├─ streamlit/             Streamlit 앱 (같은 4개 탭, Shiny 화면을 그대로 옮김)
│  ├─ app.py              네 탭을 묶는 본체
│  ├─ pca_tab.py          PCA: Shoe Search · Explain PCA · Our Shoes
│  ├─ data1_tab.py        Data 1: EDA · RQ1–3 · Audio Features · Research Findings
│  ├─ data2_tab.py        Data 2: ①곡 하나 ②원 두 개+나라 지도 ③히트맵 ④먼저 뜬 곡 히트맵
│  ├─ ai_tab.py           AI 탭 문구 (app.R의 ai_table·ai_reflection·ai_contribution과 같음)
│  ├─ pca_cache/          Shiny PCA 모델을 내보낸 파일 (build/export_pca_for_streamlit.R)
│  ├─ data1_shiny/        Shiny Data 1 결과를 내보낸 파일 (build/export_data1_for_streamlit.R)
│  ├─ data1_research/     Data 1 결과 (shiny/와 같은 파일)
│  ├─ data2/              Data 2 결과 (shiny/data2와 같은 파일)
│  ├─ analysis_data/      Data 2 결과 CSV (shiny/와 같은 파일)
│  ├─ data1_research.py · data1_story.py · data1_journey.py · data1/ · PRISM_Project2_deploy/   예전 화면 (app.py가 더 이상 쓰지 않음)
│  └─ requirements.txt
└─ build/                      Data 1 결과 묶음을 다시 만드는 코드
```

## 실행

```bash
# R Shiny
cd P3_PRISM/shiny
Rscript -e 'shiny::runApp(".", launch.browser = TRUE)'
# (RStudio: shiny/app.R 열고 Run App)

# Streamlit
cd P3_PRISM/streamlit
pip install -r requirements.txt      # 처음 한 번
streamlit run app.py                 # http://localhost:8501
```

R 패키지: shiny, magick, ggplot2, dplyr, plotly, irlba, scales

## 누가 어디를 고치나

| 고칠 것 | R Shiny | Streamlit |
|---|---|---|
| PCA (신발) | `shiny/app.R` | `streamlit/pca_tab.py` (모델을 바꾸면 `shiny/`에서 `Rscript ../build/export_pca_for_streamlit.R`) |
| Data 1 | `shiny/data1_research.R` + `data1_story.R`·`data1_audio_module.R`·`data1_english.R` | `streamlit/data1_tab.py` (rds·음향 결과를 바꾸면 `shiny/`에서 `Rscript ../build/export_data1_for_streamlit.R`) |
| Data 2 | `shiny/app.R` (`data2_ui()`, Data 2 서버 부분) | `streamlit/data2_tab.py` |
| AI 탭 | `shiny/app.R` (`output$ai_table`, `output$ai_reflection`, `output$ai_contribution`) | `streamlit/ai_tab.py` |

- Data 1은 연구 개요 → EDA → 기존 신곡 RQ1–3 → 연구 결과로 구성했습니다. 두 앱이 같은 신곡 결과와 결과 요약 그림 3개를 사용합니다. EDA에는 주제별 핵심 그래프를 배치하며 전체 그림 목록 탭은 제공하지 않습니다. 두 곡 비교는 EDA의 지속성과 확산 마지막에 배치합니다. Data1의 국가 지도는 이 두 곡 비교에만 남기며, 다른 경로 지도는 Data2에서 다룹니다. [통합 설명·필터·검증](DATA1_INTEGRATION.md)을 참고하세요.
- 두 앱은 같은 내용을 보여줘야 합니다. 한쪽 문구·숫자를 고치면 다른 쪽도 같이 고치세요.
- 화면 문구는 통계 용어 없이 씁니다. 전문 수치는 맨 아래 "통계를 아는 사람용" 접기에만 둡니다.
- Data 2 결과 CSV를 바꾸면 `shiny/analysis_data`와 `streamlit/analysis_data` 두 곳에 똑같이 넣으세요.
- R 쪽 파일을 추가·삭제하면 배포 전에 `shiny/` 안에서 `Rscript -e 'rsconnect::writeManifest(".", appPrimaryDoc = "app.R")'`로 manifest.json을 다시 만드세요.

## Data 1 결과를 다시 만들 때

앱은 모형을 새로 계산하지 않고 저장된 결과만 읽습니다. 결과 원본(일별 차트 분석 결과, 음향 분석 결과)은 이 폴더에 없고 `지원/P3`에 있습니다.

```bash
cd 지원/P3
Rscript ../../P3_PRISM/build/build_team_data1.R   # shiny/data1 과 streamlit/data1 을 함께 다시 만듦
```

## Data 1 이야기 (R Shiny)

- 문제 제기: 오래 남은 곡이 더 퍼진다, 당연한 소리일까? (단순 비교와 그 한계, 첫 7일을 나눈 이유)
- RQ 1: 첫 주에 한 나라 차트에 오래 머문 곡은 다른 나라 차트에도 더 많이 갈까? (첫날 재생 수·나라·아티스트·레이블을 맞춘 비교 포함)
- RQ 2: 첫 주에 벌써 다른 나라로 번지기 시작해서는 아닐까?
- RQ 3: 이 조건들을 알아도, 첫 주에 머문 날이 예측에 도움이 될까?
- 4. 확산된 곡은 음향 특성이 다를까? / 5. 어떤 음향 특성이 인기와 확산에 관련될까? (data1_audio_module.R, data1_audio/)
- 분석 대상

`data1_firstweek.rds`는 기존 신곡 분석 폴더(spotify_merged)에서 만듭니다.

```bash
cd P3_PRISM
Rscript build/build_data1_firstweek.R "spotify_merged 폴더 경로"
```

## 제출 전 확인할 것

- [ ] AI 탭 "What we did"의 Data 1 설명을 새 Data 1에 맞게 다시 쓰기 (두 앱 모두)
- [ ] 팀원별 성찰·기여 비율 채우기
- [ ] 과제 PDF의 세부 요구사항 다시 확인 (앱 제목 = 팀 이름, Streamlit 메인 파일 이름 등). 지금 Streamlit 제목은 "Sound to Spread", 메인 파일은 app.py
- [ ] 두 앱 배포 후 링크 확인, 12/7 23:59 이후에는 배포 앱 수정 금지
