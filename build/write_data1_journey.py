"""Write narrative assets only; no model fitting or analysis-data mutation.

P1 numbers are user-supplied and have not been checked against the missing PDF.
P2 source notes distinguish the current public app from the described summary view.
"""
import json
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
JOURNEY = {'main_question': 'What Makes a Song Last and Cross Borders?',
 'main_ko': '음악은 어떻게 오래 인기를 유지하고 여러 국가로 확산되는가?',
 'question': 'How Much Can Early Chart Performance Tell Us About Future Cross-Border Spread?',
 'question_ko': '곡의 첫 주 차트 반응은 이후 국가 간 확산을 얼마나 설명하고 예측할 수 있을까?',
 'p1': {'period': '2023–2024',
        'n': 47044,
        'median_days': 8,
        'median_markets': 1,
        'short_pct': 48.7,
        'full_pct': 12.9,
        'single_pct': 78.8,
        'ten_pct': 3.6,
        'rho': 0.25,
        'short_ten_pct': 1,
        'full_ten_pct': 10.5,
        'source': '사용자가 제공한 Project 1 PDF 21–23쪽 요약 수치. 이번 작업 환경에는 PDF 원문이 없어 페이지와 수치를 독립적으로 대조하지 '
                  '못했습니다.'},
 'period_note': 'Project 1은 2023–2024, Project 3은 2017–2018 자료입니다. 서로 다른 기간의 연구이며 47,044곡을 줄여 '
                '34,008곡으로 만든 것이 아닙니다. 기간 변경 이유는 현재 코드·문서에서 확인하지 못했습니다.',
 'cohort_definition': '2017–2018년 발매곡 중 발매 1일 전부터 30일 후 사이 한 국가 차트에 처음 진입한 신곡. 최초 진입일 '
                      '2017-04-01–2018-10-03. 선정 조건은 기존 앱 설명을 따르며 원본 선정 함수는 이 저장소에 포함되어 있지 않습니다.',
 'eda': [{'question': 'Can We Trust the Data? · 데이터 관측',
          'why': '지속성과 최초 진입을 세기 전에, 각 시장을 실제로 언제 관측했는지 확인합니다.',
          'finding': '미관측일은 곡이 없던 날과 다릅니다. 파란선은 기록 수, 회색은 미관측이며 0으로 대체하지 않습니다.',
          'next': '관측 범위를 확인했다면, 시장마다 같은 재생 수가 같은 인기인지 살펴봅니다.'},
         {'question': 'Is Popularity Comparable Across Markets? · 시장 차이',
          'why': '시장 규모가 다르면 같은 재생 수의 의미도 다릅니다. 절대 재생 수와 그날 해당 차트 안에서 차지한 비중을 비교합니다.',
          'finding': '이 그림은 선택한 시장의 기술통계입니다. RQ1은 점유율 대신 log(첫날 재생 수)와 최초 시장 고정효과로 출발 조건을 고려합니다.',
          'next': '시장 차이를 고려해도, 처음 순위가 좋은 곡은 이후 성과가 다를까요?'},
         {'question': 'Does a Strong Start Matter? · 초기 인기',
          'why': '초기 정보와 이후 성과를 겹치지 않게 나누어 출발 조건의 역할을 탐색합니다.',
          'finding': '첫날 설계는 2–90일, 첫 주 설계는 8–90일을 봅니다. 미래 기간이 달라 두 그림의 수치를 같은 성과처럼 비교하지 않습니다.',
          'next': '출발 조건을 고려하기에 앞서 오래 남음과 새 나라 진입의 정의를 명확히 합니다.'},
         {'question': 'What Does It Mean to Last and Spread? · 지속성과 확산',
          'why': 'Project 2의 요약 관계를 일별 자료로 다시 확인합니다. 연속·누적 등장과 최초 동시 진입·이후 신규 진입을 분리합니다.',
          'finding': '평균 진입 국가는 늘지만 네 집단의 중앙값은 모두 1개국입니다. 소수의 넓게 확산된 곡이 평균을 높일 수 있습니다.',
          'next': 'Why Do Songs with Similar Beginnings Have Different Outcomes? · 비슷하게 출발한 곡들이 서로 '
                  '다른 확산 결과를 보이는 이유는 무엇일까?'}],
 'rq_next': ['하지만 이 관계는 첫 주에 이미 시작된 확산과 관련되어 있지 않을까요?',
             '첫날 조건과 첫 주 확산을 알아도, 체류일은 추가 예측 정보를 제공할까요?',
             '차트 반응뿐 아니라 음악 자체의 특성도 확산에 관한 정보를 제공할까요?'],
 'limits': ['관측된 관련성은 인과관계가 아닙니다.',
            '차트 진입은 전체 Spotify 청취 행동과 같지 않습니다.',
            '차트에 오른 곡을 분석하므로 전체 발매곡의 성공 여부를 예측하는 연구가 아닙니다.',
            '최초 관측 진입일은 실제 최초 진입일과 다를 수 있습니다.',
            '국가 시장 진입은 아티스트 국적 기준 해외 진출과 다릅니다.',
            '신곡·전체 곡·음향 매칭 집단을 구분해야 합니다.',
            '아티스트 분리 교차검증은 시간순 외부 검증이 아닙니다.',
            'Project 1과 Project 3의 기간과 표본 범위가 다릅니다.'],
 'transition': 'Data1에서는 어떤 곡이 다른 국가로 확산될 가능성이 높은지 살펴봤습니다. 이제 개별 곡에서 국가 간 관계로 관점을 넓혀, Data2에서 어느 '
               '국가 사이에 어떤 확산 패턴이 나타나는지 살펴봅니다.',
 'project2_source_note': '공유된 Project 2 공개 URL은 브라우저에서 확인했습니다. 현재 Data1은 2017–2022년 최초 진입·경로 '
                         '지도(146,612곡·70시장)를 제공합니다. 요청서의 곡별 요약 분석 버전과 현재 공개 화면은 다릅니다. 여기서는 요약 지표만 '
                         '비교할 때 남는 시간 순서의 한계를 설명합니다.'}

if __name__ == "__main__":
    for app in ["shiny", "streamlit"]:
        target = ROOT / app / "data1_research/journey.json"
        target.write_text(json.dumps(JOURNEY, ensure_ascii=False, indent=2) + "\n")
