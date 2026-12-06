# Shiny 공통 UI · Data1 스타일 기준

2026-12-06 사용자 요청에 따라 Project 3 Shiny 전체(PCA·Data1·Data2·AI)의 화면 스타일을 현재 Data1에 맞췄습니다. Project 2 공개 앱이나 Streamlit은 수정하지 않았습니다.

## 디자인

- 흰 배경, 초록 `#14633F`, 본문 `#26312B`, 보조 글자 `#52685B`, 테두리 `#E5EAE7`, 연한 패널 `#F4F8F5`.
- 콘텐츠 폭 1080px, 카드 모서리 8px·내부 여백 26×28px.
- 상단 메뉴·하위 탭에 같은 초록 선택 상태, 입력창·슬라이더·버튼에 같은 강조색.
- 기존 표를 연한 초록 머리글과 일관된 행 간격으로 표시.
- 작은 화면용 줄바꿈·카드 여백·표 가로 스크롤 CSS 포함. 실제 작은 화면 브라우저 검증은 별도로 필요합니다.

## 구현과 보존

`shiny/app.R`의 원래 `ui`를 만든 다음 `prism_ui.R`의 `prism_style_ui(ui)`를 호출합니다. 원래 UI 노드의 ID·옵션·기본값·이벤트 연결을 유지하며 제목 단위로 카드 컨테이너만 추가합니다. Data1 UI 노드 전체는 그대로 통과시킵니다.

- PCA: 기존 세 하위 탭·사진 선택·K·결과를 유지하며 탭·입력 패널·설명 카드의 스타일을 통일합니다.
- Data2: 원래 함수와 서버·지도·필터는 그대로입니다. 렌더링 단계에서 기존 다섯 분석 섹션을 카드로 감싸고 KPI·안내·입력창 스타일만 맞춥니다.
- AI: 윤리 문구·서명·표·성찰은 그대로이며 기존 제목에 맞춰 카드로 구분합니다.
- 음향: 모듈·원자료·모형·결과·기존 시각화를 변경하지 않습니다.
- 그래프 안의 의미 있는 색·수치·축·범례는 변경하지 않습니다.

이전 요청의 Data2 디자인 보존 범위는 이번 ‘Shiny 전체를 Data1 형식으로 통일’ 요청에 따라 화면 스타일에 한해 확장했습니다. 분석 내용과 기능은 보존합니다.

## 검증

- `Rscript tests/check_shiny_theme.R` 통과: 실제 전체 앱 UI의 변경 전·후 ID 목록, 모든 input/select/textarea/button의 HTML(옵션·기본값 포함), Data1 원본 UI 노드가 동일합니다. 카드·CSS 연결도 확인합니다. 이 테스트는 전체 앱의 기존 신발 PCA 초기화를 실행합니다.
- `Rscript tests/check_data1.R` 통과: 기존 EDA·RQ·추정치·AUC·지도·빈 필터·음향 UI 및 필터.
- `python tests/check_data1_scope.py` 통과: 허용한 Data1 import와 UI hook 외 메인 코드가 원본과 같고 음향 모듈·기존 분석 자료 2,063개가 그대로입니다.
- 실제 Chrome에서 PCA 세 하위 탭, Data1 EDA, Data2, AI를 열어 확인했습니다. 사진 번호 1→2에서 PCA 결과가 바뀌고, Data2 언어 보정을 켜면 기존 값 1.47→1.22로 전환되며, AI 표 5행이 표시되는 것을 확인했습니다.
- Shiny manifest에 공통 UI 모듈·CSS 파일과 실제 체크섬을 추가했습니다.

로그: `tests/shiny_theme_test_run.log`, `tests/data1_r_test_run.log`, `tests/data1_scope_test_run.log`.

## 파일

- `shiny/prism_ui.R`: 기존 UI를 재사용하는 카드·페이지 컨테이너.
- `shiny/www/prism-theme.css`: 공통 화면 스타일.
- `shiny/app.R`: UI adapter 호출만 추가. 서버·분석 함수는 그대로.
- `shiny/manifest.json`: 새 파일 체크섬.
- `tests/check_shiny_theme.R`: 실제 통합 UI 보존 검사.
- `tests/check_data1_scope.py`: 이번에 허용한 UI hook만 제외하고 원본 비교 유지.

실행: 저장소 루트에서 `Rscript -e 'shiny::runApp("shiny",port=3861)'`.
