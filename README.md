# P3 · PRISM — 팀 공동 작업 폴더

R Shiny 앱과 Streamlit 앱을 실행·배포하는 데 필요한 파일만 모았습니다.
두 앱은 각자 폴더 안에서 혼자 돌아가도록 데이터를 따로 갖고 있습니다 (배포할 때 폴더 하나만 올리면 됨).

```
P3_PRISM/
├─ shiny/                 R Shiny 앱 (탭: PCA · Data 1 · Data 2 · AI)
│  ├─ app.R               앱 본체: PCA, Data 2, AI 탭 + Data 1 불러오기
│  ├─ data1_story.R       Data 1 화면·서버 (6장면)
│  ├─ data1/              Data 1 결과 묶음 (data1_story.rds)
│  ├─ analysis_data/      Data 2 결과 CSV (이주·언어·차트 겹침)
│  ├─ shoes/ shoes_meta.csv selfcheck/ our_shoes/   PCA(신발) 사진
│  └─ manifest.json       Posit Connect 배포용 (파일을 추가·삭제하면 다시 만들기)
├─ streamlit/             Streamlit 앱 (같은 4개 탭)
│  ├─ app.py              앱 본체: PCA, Data 2, AI 탭 + Data 1 불러오기
│  ├─ data1_story.py      Data 1 화면 (R과 같은 6장면)
│  ├─ data1/              Data 1 결과 (CSV/JSON)
│  ├─ analysis_data/      Data 2 결과 CSV (shiny/와 같은 파일)
│  ├─ PRISM_Project2_deploy/   신발 사진 (app.py가 이 폴더 이름으로 찾음)
│  └─ requirements.txt
└─ build/build_team_data1.R    Data 1 결과 묶음을 다시 만드는 코드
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
| PCA (신발) | `shiny/app.R` | `streamlit/app.py` |
| Data 1 | `shiny/data1_story.R` | `streamlit/data1_story.py` |
| Data 2 | `shiny/app.R` (`data2_ui()`, Data 2 서버 부분) | `streamlit/app.py` (`with tab2:`) |
| AI 탭 | `shiny/app.R` (`output$ai_table`, `output$ai_reflection`) | `streamlit/app.py` (`with tab_ai:`) |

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

## Data 1 이야기 (6장면)

1. 비슷하게 시작한 두 곡, 90일 뒤엔? — Bodak Yellow(45개국으로 퍼짐) vs When It Rains It Pours(미국에만 89일)
2. 오래 남은 곡은 멀리도 퍼졌을까? — 60일 넘게 남은 곡의 68%는 새 나라 0곳
3. 첫날 순위가 좋으면? — 약 23일 더 남지만, 새 나라 수는 아티스트 과거 성적을 맞추면 차이 없음
4. 퍼진 곡은 소리가 다를까? — 음향 830개 특징 PCA, 퍼진 곡이 따로 모이지 않음 (1,037곡)
5. 무엇을 알면 맞힐까? — 첫 주 반응을 더하면 오르고(79%→83%), 소리를 더하면 안 오름
6. 곡은 어느 나라로 건너갔을까? → Data 2로

## 제출 전 확인할 것

- [ ] AI 탭 "What we did"의 Data 1 설명을 새 Data 1에 맞게 다시 쓰기 (두 앱 모두)
- [ ] 팀원별 성찰·기여 비율 채우기
- [ ] 과제 PDF의 세부 요구사항 다시 확인 (앱 제목 = 팀 이름, Streamlit 메인 파일 이름 등). 지금 Streamlit 제목은 "Sound to Spread", 메인 파일은 app.py
- [ ] 두 앱 배포 후 링크 확인, 12/7 23:59 이후에는 배포 앱 수정 금지
