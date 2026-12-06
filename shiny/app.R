# Project 2: PCA를 이용한 신발 이미지 검색 앱
# 발표 전에는 이미지 전처리, PCA, 거리, 예측, 시각화가 어떻게 이어지는지
# 팀원 모두가 설명할 수 있어야 한다.

# 앱에서 직접 사용하는 패키지를 한곳에서 불러온다.
# 패키지 설치는 app.R 안에서 하지 않고, 실행 전에 install.packages()로 한 번만 한다.
library(shiny)    # 웹 앱의 화면(UI)과 서버 로직을 만든다.
library(magick)   # 사진을 읽고 64 x 64 흑백 이미지로 바꾼다.
library(ggplot2)  # PCA 점수 지도와 막대그래프를 그린다.
library(dplyr)    # Data 1을 필터링하고 그룹별 통계를 계산한다.
library(plotly)    # Data 1·2의 지도와 산점도에서 hover와 선택을 제공한다.
library(irlba)    # 큰 이미지 행렬에서 앞쪽 주성분만 빠르게 계산한다.
library(scales)   # 그래프의 비율을 백분율 형식으로 표시한다.
# 업로드할 수 있는 사진의 최대 크기를 10MB로 제한한다.
options(shiny.maxRequestSize = 10 * 1024^2)

# ---- Team configuration -----------------------------------------------------
# 앱의 제목과 브라우저 창 제목에 사용할 팀 이름이다.
team_name <- "PRISM"
# AI 탭의 서명과 개인 성찰 표에 표시할 팀원 이름이다.
team_members <- c("Juwon Lee", "Jiwon Hyung", "Seungyeon Yoo", "Moona Cho", "Kamelia Daddi")

# L은 R에서 정수(integer)를 뜻한다. 모든 사진을 64 x 64로 통일하므로
# 사진 한 장은 64^2 = 4,096개의 픽셀 값으로 표현된다.
image_size <- 64L
pixel_count <- image_size^2

# 최대 100개의 주성분을 계산해 슬라이더와 비교 그래프에서 사용한다.
max_pcs <- 100L
# 기본 검색에는 앞쪽 주성분 42개를 사용하며, 슬라이더로 값을 바꿀 수 있다.
# 발표와 앱의 기본 검색에 사용할 팀 설정값이다.
DEFAULT_K <- 42L
# 앱에서 인정하는 네 가지 정답 라벨과 득표 표의 표시 순서이다.
categories <- c("Boots", "Sandals", "Shoes", "Slippers")

# 아래 경로는 app.R이 있는 폴더를 기준으로 한 상대 경로이다.
# 카탈로그 신발 사진 폴더이다.
catalog_dir <- "shoes"
# 카탈로그 사진의 id와 종류가 적힌 CSV 파일이다.
metadata_path <- "shoes_meta.csv"
# 확인용 사진과 정답 labels.csv가 있는 폴더이다.
selfcheck_dir <- "selfcheck"
# 파일명에 이름과 종류를 적은 팀원 사진 폴더이다.
our_shoes_dir <- "our_shoes"
# Data 1·2 탭에서 사용하는 사전 계산 Spotify·이동 네트워크 파일이다.
# 배포 폴더의 analysis_data에 파일이 있으면 그것을, 없으면 상위 폴더의 analysis_data를 파일별로 사용한다.
# (폴더만 있고 파일이 없는 경우에도 Data 1·2가 비활성화되지 않도록 파일 단위로 확인한다.)
analysis_candidates <- c("analysis_data", file.path("..", "analysis_data"))
find_data <- function(...) {
  for (root in analysis_candidates) {
    path <- file.path(root, ...)
    if (file.exists(path)) return(path)
  }
  file.path(analysis_candidates[1], ...)
}
network_routes_path <- find_data("02_derived", "migration_network", "chart_transition_vs_migration_edges_2017_2022.csv")
network_codes_path <- find_data("02_derived", "migration_network", "matched_markets.csv")
similarity_summary_path <- find_data("02_derived", "migration_network", "chart_similarity", "country_pair_chart_similarity_summary.csv")
similarity_coverage_path <- find_data("02_derived", "migration_network", "chart_similarity", "country_month_coverage.csv")
# 나라 코드(MX)를 한글 이름(멕시코)으로 바꾸는 표 (앱 표시용)
names_ko_path <- find_data("02_derived", "migration_network", "app_support", "market_names_ko.csv")

# 핵심 데이터가 없으면 뒤에서 이해하기 어려운 오류가 나므로 시작할 때 확인한다.
if (!dir.exists(catalog_dir) || !file.exists(metadata_path)) {
  stop("shoes/ and shoes_meta.csv must be beside app.R.", call. = FALSE)
}

# ---- 1. 이미지 전처리 -------------------------------------------------------
# 카탈로그, self-check, 업로드 사진에 반드시 같은 전처리를 적용해야
# PCA 좌표와 거리를 공정하게 비교할 수 있다.
# 입력: 이미지 파일 경로 1개
# 출력: 길이 4,096의 숫자 벡터(각 값은 0=검정, 255=흰색)
read_shoe <- function(path) {
  # 1) 파일을 magick 이미지 객체로 읽는다.
  img <- magick::image_read(path)
  # 2) 원본 비율과 관계없이 정확히 64 x 64로 맞춘다. !는 강제 크기 지정이다.
  img <- magick::image_resize(img, sprintf("%dx%d!", image_size, image_size))
  # 3) 색상 정보를 제거해 모든 사진을 한 개의 밝기 채널로 통일한다.
  img <- magick::image_convert(img, colorspace = "gray", format = "png")
  # 4) 픽셀을 정수로 꺼낸다. 정상이라면 정확히 4,096개여야 한다.
  pixels <- as.integer(magick::image_data(img, channels = "gray"))
  if (length(pixels) != pixel_count) stop("Image conversion failed: ", path)
  # 5) 64 x 64 행렬의 행 방향 순서가 맞도록 전치(t)한 뒤 벡터로 편다.
  as.numeric(t(matrix(pixels, image_size, image_size)))
}

# 길이 4,096의 벡터를 다시 64 x 64 이미지로 그리는 보조 함수이다.
# signed=FALSE: 일반 사진처럼 0~255 밝기로 표시한다.
# signed=TRUE : 평균과의 차이/eigenshoe처럼 음수와 양수가 모두 있는 값을 표시한다.
plot_shoe <- function(x, title = "", signed = FALSE) {
  # read_shoe()에서 전치해 펼쳤던 벡터를 다시 전치하여 원래 방향으로 복원한다.
  # 이 t()가 없으면 이미지의 행과 열이 바뀌어 신발이 돌아가 보인다.
  z <- t(matrix(x, image_size, image_size))
  # 새 그림 영역을 준비한다.
  plot.new()
  # 그림을 놓을 가로·세로 좌표를 0~1로 정하고 한 단위의 길이를 같게 한다.
  plot.window(c(0, 1), c(0, 1), asp = 1)
  if (signed) {
    # 가장 큰 절댓값을 기준으로 -1~1 범위에 맞춘다.
    # 양수와 음수를 같은 기준으로 비교하기 위한 과정이다.
    lim <- max(abs(z), na.rm = TRUE)
    # 0이나 유효하지 않은 값으로 나누는 일을 막기 위해 lim을 1로 대체한다.
    if (!is.finite(lim) || lim == 0) lim <- 1
    # 절댓값 기준으로 나눈 뒤 각 값을 -1~1 안으로 제한한다.
    scaled <- pmax(-1, pmin(1, z / lim))
    # -1~1을 0~1로 바꾼다. 음수는 어둡게, 0은 중간 회색, 양수는 밝게 표시한다.
    gray_pixels <- grDevices::gray((scaled + 1) / 2)
    # 색 목록을 64 x 64로 배치하고 그릴 수 있는 래스터 이미지로 바꾼다.
    raster <- as.raster(matrix(gray_pixels, image_size, image_size))
  } else {
    # 실제 사진의 픽셀 범위를 0~255로 제한하고 gray()가 요구하는 0~1로 바꾼다.
    # gray()는 행렬 차원을 없애므로 matrix()로 64 x 64 차원을 다시 붙인다.
    gray_pixels <- grDevices::gray(pmax(0, pmin(255, z)) / 255)
    # 색 목록을 64 x 64로 배치하고 그릴 수 있는 래스터 이미지로 바꾼다.
    raster <- as.raster(matrix(gray_pixels, image_size, image_size))
  }
  # 좌표 영역 전체에 이미지를 그리고 픽셀 사이의 보간은 사용하지 않는다.
  rasterImage(raster, 0, 0, 1, 1, interpolate = FALSE)
  # 이미지 영역의 테두리를 그린다.
  box()
  # 이미지 위에 전달받은 제목을 표시한다.
  title(main = title)
}

# ---- 2. 카탈로그 검사와 PCA 모델 만들기 -------------------------------------
# metadata의 각 행은 신발 이미지 한 장과 대응한다.
metadata <- read.csv(metadata_path, stringsAsFactors = FALSE)
# id/category 열과 정확히 2,000개 행이 있는지 확인한다.
if (!all(c("id", "category") %in% names(metadata)) || nrow(metadata) != 2000L) {
  stop("shoes_meta.csv must have 2,000 rows and id/category columns.")
}
# id 오름차순으로 행을 정렬하고 drop=FALSE로 표 형태를 유지한다.
metadata <- metadata[order(metadata$id), , drop = FALSE]
# id=1이면 shoes/0001.png가 되도록 실제 파일 경로를 만든다.
catalog_paths <- file.path(catalog_dir, sprintf("%04d.png", metadata$id))
# 경로 목록 중 실제 파일이 하나라도 없으면 실행을 멈춘다.
if (any(!file.exists(catalog_paths))) stop("Catalogue images are missing.")

# 2,000장의 이미지를 읽어 PCA 모델을 새로 만드는 함수이다.
build_model <- function() {
  # 오래 걸릴 수 있는 작업의 진행 상황을 R 콘솔에 알린다.
  message("Reading 2,000 catalogue images...")
  # vapply 결과는 처음에 4096 x 2000이므로 t()로 전치한다.
  # X의 크기: 2,000행(사진) x 4,096열(픽셀)
  X <- t(vapply(catalog_paths, read_shoe, numeric(pixel_count)))
  # 오래 걸릴 수 있는 작업의 진행 상황을 R 콘솔에 알린다.
  message("Computing the first 100 principal components...")
  # 같은 데이터에서 항상 재현 가능한 결과를 얻기 위한 난수 시드이다.
  set.seed(39209)
  # center=TRUE: 각 픽셀에서 평균 이미지를 뺀 뒤 PCA를 수행한다.
  # scale.=FALSE: 모든 픽셀이 같은 0~255 단위이므로 표준편차로 나누지 않는다.
  # prcomp_irlba는 전체 4,096개 대신 필요한 앞 100개 PC를 효율적으로 계산한다.
  fit <- irlba::prcomp_irlba(X, n = max_pcs, center = TRUE, scale. = FALSE)

  # 각 PC가 전체 픽셀 변동 중 얼마를 설명하는지 구하기 위한 전체 분산이다.
  total_var <- sum(apply(X, 2, stats::var))
  # 평균 이미지, PC 방향, 점수, 설명 분산과 메타데이터를 한 객체에 보관한다.
  ans <- list(
    # mean: 길이 4,096의 평균 신발
    # rotation: 4,096 x 100 행렬, 각 열은 하나의 eigenshoe(PC 방향)
    # scores: 2,000 x 100 행렬, 각 카탈로그 사진의 PCA 좌표
    mean = fit$center, rotation = fit$rotation,
    # scores는 사진별 PC 점수이고 sdev는 PC 점수의 표준편차이다.
    scores = fit$x, sdev = fit$sdev,
    # 각 PC의 분산을 전체 픽셀 분산으로 나누어 설명 분산 비율을 구한다.
    explained = fit$sdev^2 / total_var, metadata = metadata
  )
  # 계산한 결과 목록을 함수의 반환값으로 돌려준다.
  ans
}

# 앱을 시작할 때마다 전체 카탈로그로 PCA 모델을 새로 계산한다.
catalog <- build_model()

# ---- 3. PCA 좌표, 복원, 최근접 검색 ----------------------------------------
# 새 사진 x를 PCA 공간의 첫 k개 좌표로 변환한다.
# 수식: z = (x - 평균) %*% rotation[, 1:k]
# 입력 x는 길이 4,096, 출력 z는 길이 k이다.
query_scores <- function(x, k = max_pcs) {
  # 사진에서 평균을 빼고 PC 방향에 투영한 뒤, 결과의 불필요한 차원을 없앤다.
  drop((x - catalog$mean) %*% catalog$rotation[, seq_len(k), drop = FALSE])
}

# 첫 k개 PCA 좌표만 사용해 사진을 픽셀 공간으로 되돌린다.
# 수식: 복원 사진 = 평균 + rotation[, 1:k] %*% z
# k가 커질수록 보통 원본의 세부 정보를 더 많이 복원한다.
reconstruct <- function(x, k) {
  z <- query_scores(x, k)
  # 선택한 PC들의 기여분을 합하고 평균 이미지를 더해 픽셀 값으로 복원한다.
  drop(catalog$mean + catalog$rotation[, seq_len(k), drop = FALSE] %*% z)
}

# 선택 사진과 가장 가까운 카탈로그 신발 5개를 찾고 카테고리를 예측한다.
# exclude_id: 카탈로그 사진으로 검색할 때 자기 자신을 결과에서 제외할 id
# true_label: 정답을 아는 경우 예측이 맞았는지 확인하기 위한 실제 카테고리
find_matches <- function(x, k, exclude_id = NA_integer_, true_label = NA_character_) {
  # 선택 사진을 길이 k의 PCA 좌표로 바꾼다.
  z <- query_scores(x, k)
  # 카탈로그 사진마다 첫 k개 PCA 점수를 한 행씩 가져온다.
  catalogue_scores <- catalog$scores[, seq_len(k), drop = FALSE]
  # 각 사진과 선택 사진의 점수 차이에 유클리드 거리 공식을 적용한다.
  # apply(..., 1, ...)에서 1은 행 단위로 함수를 실행한다는 뜻이다.
  distance <- apply(catalogue_scores, 1, function(one_shoe) {
    sqrt(sum((one_shoe - z)^2))
  })
  if (!is.na(exclude_id)) {
    # 자기 자신과의 거리는 항상 0이므로 Inf로 바꿔 Top 5에 들어가지 않게 한다.
    own_row <- match(exclude_id, catalog$metadata$id)
    if (!is.na(own_row)) distance[own_row] <- Inf
  }
  # 거리가 작은 순서대로 앞의 5개 행을 선택한다.
  rows <- order(distance)[1:5]
  top <- catalog$metadata[rows, c("id", "category"), drop = FALSE]
  # 검색 순서에 맞는 거리를 Top 5 표에 추가한다.
  top$distance <- distance[rows]
  # Top 5 사진을 그릴 때 사용할 실제 파일 경로를 추가한다.
  top$path <- catalog_paths[rows]

  # Top 5에 가장 많이 등장한 카테고리를 최종 예측으로 사용한다.
  # factor(..., levels=categories)를 사용하면 0표인 카테고리도 표에 남는다.
  counts <- table(factor(top$category, levels = categories))
  # 가장 많은 표를 받은 카테고리를 모두 찾는다. 동률이면 여러 개가 남는다.
  tied <- names(counts)[counts == max(counts)]
  # 2-2-1 동률이면 top이 이미 거리순이므로 동률 카테고리 중 가장 가까운 것을 고른다.
  prediction <- top$category[which(top$category %in% tied)[1]]
  # 정답을 모르면 NA, 알면 TRUE/FALSE를 반환한다.
  correct <- if (is.na(true_label) || !nzchar(true_label)) NA else identical(prediction, true_label)
  # 화면 여러 곳에서 재사용할 값들을 하나의 list로 묶는다.
  list(top = top, votes = counts, prediction = prediction, correct = correct, score = z)
}

# ---- 4. Self-check, 팀 사진, Project 1 데이터 준비 --------------------------
# self-check 사진 파일명과 실제 카테고리의 대응표이다.
selfcheck_labels <- read.csv(file.path(selfcheck_dir, "labels.csv"), stringsAsFactors = FALSE)

# 팀 사진 파일명 형식 Member_Category_Number.jpg에서 이름과 카테고리를 분리한다.
parse_our_shoe <- function(path) {
  # 확장자를 제거한 파일명을 밑줄로 나눠 이름·카테고리·번호를 구분한다.
  bits <- strsplit(tools::file_path_sans_ext(basename(path)), "_", fixed = TRUE)[[1]]
  data.frame(
    # 전체 경로, 파일명, 첫 번째 조각인 팀원 이름을 저장한다.
    path = path, file = basename(path), member = bits[1],
    # 두 번째 조각이 인정된 종류일 때만 정답으로 쓰고, 아니면 NA로 둔다.
    category = if (length(bits) >= 2 && bits[2] %in% categories) bits[2] else NA_character_,
    # 문자열을 factor로 자동 변환하지 않고 문자형 그대로 보관한다.
    stringsAsFactors = FALSE
  )
}
# jpg/jpeg/png 확장자를 가진 팀 사진만 찾는다.
our_paths <- if (dir.exists(our_shoes_dir)) {
  list.files(our_shoes_dir, "\\.(jpg|jpeg|png)$", full.names = TRUE, ignore.case = TRUE)
} else character()
# 각 사진의 경로, 파일명, 팀원, 실제 카테고리를 한 데이터프레임으로 합친다.
our_info <- if (length(our_paths)) do.call(rbind, lapply(our_paths, parse_our_shoe)) else {
  data.frame(path = character(), file = character(), member = character(), category = character())
}

# Spotify chart diffusion and international mobility files are derived in advance.
# The 10 GB source chart is never loaded by the app.

# ---- Data 2 공통 문구: Streamlit(app.py)의 같은 이름 상수와 문장을 맞춘다 ---------------
# 화면 문구는 통계 용어 없이 쓴다. 전문 수치는 맨 아래 "통계를 아는 사람용" 접기에만 둔다.
TXT_SAMPLE <- "자료: Spotify 나라별 일간 차트 2017–2022 · 70개 나라 · 나라쌍 4,830개(A→B와 B→A를 따로 셈)"
TXT_SIMILARITY_SAMPLE <- "56개 나라 · 나라쌍 1,540개"
TXT_CAUSAL <- "함께 나타나는 경향을 보여줄 뿐, 이주가 노래를 퍼뜨린다는 원인과 결과를 증명하지는 않습니다. 이주량은 실제로 센 숫자가 아니라 추정치입니다."
TXT_TRANSITION_DEF <- "한 곡이 A나라 차트에 먼저 오르고, 그 뒤 다른 날 B나라 차트에 처음 오르면 'A→B로 노래 1곡이 이어졌다'고 셉니다. 같은 날 오른 나라끼리는 순서를 정하지 않습니다."
TXT_RATIO_DEF <- paste0("두 나라 사이에 특별한 관계가 없었다면 이어졌을 곡 수(보통)와 실제 곡 수를 비교한 값입니다. ",
                        "예: 멕시코는 다른 나라로 모두 4,737곡을 넘겼고, 과테말라는 다른 나라들에서 모두 6,090곡을 받았습니다. ",
                        "특별한 관계가 없다면 멕시코→과테말라는 약 69곡이어야 하는데, 실제로는 314곡이라 '보통보다 4.6배'입니다. ",
                        "1배는 보통만큼, 0.5배는 보통의 절반입니다. 곡 수를 그대로 쓰면 노래를 많이 받는 큰 나라가 저절로 위에 오기 때문에 이렇게 비교합니다.")
TXT_LANG_DEF <- "두 나라의 공용어(공식 언어)가 하나라도 같으면 '같은 말'입니다. 예: 멕시코–스페인(스페인어), 미국–영국(영어). 나라쌍 4,830개 중 534개가 같은 말입니다."
TXT_CONTROL_DEF <- "이주가 많은 나라쌍과 적은 나라쌍을 공정하게 비교하려고, 나라 크기·거리·대륙·같은 말 여부가 비슷한 나라쌍끼리 비교한 것처럼 계산하는 것입니다."
TXT_MAIN <- paste0("노래는 사람을 따라 퍼지는 것처럼 보입니다. 그런데 그중 절반쯤은 같은 말을 쓰는 나라끼리라서 생긴 것입니다. ",
                   "그래도 말이 다른 나라 사이에서는 사람이 많이 오갈수록 노래도 더 건너갑니다. 사람이 언어의 벽을 넘는 다리가 되는 셈입니다.")
TXT_STREAM <- paste0("곡을 차트에 처음 오른 날의 재생 수로 세 그룹(적음·중간·많음)으로 나눴습니다. ",
                     "큰 히트곡이 이어진 곡 대부분을 차지하지만, 이주와의 관계는 세 그룹이 비슷합니다.")
TXT_LIMITS <- c(
  "이주량은 나라쌍별 연간 추정치(2017–2022 평균)이며 실제로 센 숫자가 아닙니다.",
  "개인이 실제로 무엇을 들었는지는 보지 않았습니다. 차트에 오른 순서만 봅니다.",
  "2017년 이후에 Spotify가 들어온 15개 나라(예: 한국 2021년 2월)는 서비스 첫날 차트에 있던 곡이 모두 그날 '처음 오름'으로 기록됩니다. 이런 나라와 기록을 빼고 다시 계산해도 결론은 같았습니다(위 표).",
  "'같은 말'은 공식 언어 기준이라 실제로 많이 쓰는 언어와 다를 수 있습니다(예: 미국의 스페인어는 공식 언어가 아니라 잡히지 않음).")
TXT_STATS <- c(
  "검정: 나라 이름표를 무작위로 999번 섞어 같은 계산을 반복하는 순열 검정(QAP, 다중회귀). p=.001은 999번에서 가능한 가장 작은 값입니다.",
  "조건 맞추기: 출발·도착 나라 효과(나라 크기), 로그 거리, 같은 UN 지역, 공용어 공유를 넣은 다중회귀. 그림 ②는 편회귀(added-variable) 그림입니다.",
  "'이주 10배 → 노래 x배'는 log(1+이주)–log(1+전이) 회귀 기울기 b를 10^b로 바꾼 값입니다.",
  "③의 차이 검정은 이주×공용어 상호작용(MRQAP, 이중 semi-partialling)입니다.",
  "⑤의 겹침은 같은 달 두 나라 차트 곡 목록의 Jaccard 유사도 월평균입니다.")
LANG_COLORS <- c("#5B7DB1", "#D9822B")   # [다른 말, 같은 말] = shared + 1
LANG_NAMES <- c("다른 말", "같은 말")
MIN_RATIO_TRANSITIONS <- 10
REGION_KO <- c(Africa = "아프리카", Americas = "아메리카", Asia = "아시아", Europe = "유럽", Oceania = "오세아니아")
LADDER_COMBOS <- c(0, 8, 12, 14, 15)     # 아무것도 안 맞춤 → 나라 크기 → +거리 → +대륙 → +같은 말
LADDER_LABELS <- c("아무것도 안 맞춤", "나라 크기 맞춤", "+ 거리", "+ 대륙", "+ 같은 말")
MIGRATION_LEVELS <- c("아주 적음", "적음", "보통", "많음", "아주 많음")
GEO_LAYOUT <- list(showland = TRUE, landcolor = "#F1F3F5", showcountries = TRUE, countrycolor = "#D0D4D9",
                   projection = list(type = "natural earth"))

fmt_r <- function(x) sprintf("%.3f", x)
fmt_p <- function(x) sub("^0", "", sprintf("%.3f", x))
fmt_int <- function(x) formatC(round(x), format = "f", digits = 0, big.mark = ",")
times <- function(x) sprintf("%.2f배", x)
vs_usual <- function(x) sprintf("보통보다 %.1f배", x)
region_ko <- function(g) ifelse(g %in% names(REGION_KO), REGION_KO[g], g)
plain_chance <- function(p) ifelse(p < 0.05, "우연으로 보기 어려움", "우연일 수도 있음")
# pandas가 쓴 True/False 열은 R이 문자로 읽으므로 논리형으로 바꾼다.
read_utf8 <- function(path) {
  d <- read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8")
  for (col in names(d)) if (is.character(d[[col]]) && all(d[[col]] %in% c("True", "False"))) d[[col]] <- d[[col]] == "True"
  d
}
names_ko <- if (file.exists(names_ko_path)) { n <- read.csv(names_ko_path, stringsAsFactors = FALSE, encoding = "UTF-8"); setNames(n$name_ko, n$market) } else character(0)
# 나라 코드(MX)를 한글 이름(멕시코)으로. 이름표가 없으면 코드를 그대로 쓴다.
ko <- function(code) unname(ifelse(code %in% names(names_ko), names_ko[code], code))
dotted_hline <- function(y) list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = y, y1 = y, line = list(dash = "dot", color = "#888"))
hline_note <- function(text) list(list(x = 1, xref = "paper", y = 1, yref = "y", text = text, showarrow = FALSE,
                                       xanchor = "right", yanchor = "top", font = list(color = "#666")))

# Data 2 경로 지도는 방향쌍 표와 시장 코드표만 있으면 된다.
network_ready <- all(file.exists(c(network_routes_path, network_codes_path)))
if (network_ready) {
  market_codes <- read_utf8(network_codes_path)
  chart_routes <- read_utf8(network_routes_path)
  chart_routes$route_label <- paste(chart_routes$source_market, chart_routes$target_market, sep = " → ")
  iso3_of <- setNames(market_codes$migration_iso3, market_codes$spotify_iso2)
} else {
  chart_routes <- market_codes <- NULL
  iso3_of <- character(0)
}

# Data 2: code/analyze_migration_language_transitions.py 결과 (language_analysis/)
lang_path <- function(name) find_data("02_derived", "migration_network", "language_analysis", name)
lang_files <- c(
  pairs = "language_pair_features.csv", lookup = "market_language_lookup.csv",
  switch = "control_switch_summary.csv", points = "control_switch_points.csv",
  interaction = "migration_language_interaction.csv", bins = "migration_language_bins.csv", heat = "flow_heatmaps.csv",
  stream = "stream_group_language_qap.csv", stream_points = "stream_group_points.csv",
  sim_ladder = "similarity_control_ladder.csv", sim_medians = "similarity_by_language_region.csv",
  robustness = "robustness_language_censoring.csv", annual = "annual_association_active_markets.csv")
lang_ready <- network_ready && file.exists(similarity_summary_path) && all(file.exists(vapply(lang_files, lang_path, "")))
if (lang_ready) {
  L <- lapply(lang_files, function(f) read_utf8(lang_path(f)))
  pairs_d2 <- L$pairs
  # 점 자료에 같은 말 여부를 붙인다 (색 구분용).
  shared_of <- setNames(pairs_d2$shared_official_language, paste(pairs_d2$source_market, pairs_d2$target_market))
  L$points$shared <- unname(shared_of[paste(L$points$source_market, L$points$target_market)])
  # 조건을 바꿔도 축이 움직이지 않도록 전체 조합 기준으로 축 범위를 고정한다.
  point_ranges <- list(x = range(L$points$migration_adjusted_log1p), y = range(L$points$transitions_adjusted_log1p))
  inter_row <- L$interaction[L$interaction$term == "migration_x_shared_official_language", ][1, ]
  d2_markets <- sort(L$lookup$market)
  d2_blocs <- L$lookup$language_bloc[match(d2_markets, L$lookup$market)]
  d2_market_choices <- setNames(d2_markets, ifelse(d2_blocs == "기타", ko(d2_markets), sprintf("%s (%s권)", ko(d2_markets), d2_blocs)))
  # 차트 겹침 표에 같은 말 여부를 lookup의 공식 언어 목록으로 계산해 붙인다 (원본 CSV는 바꾸지 않음).
  official <- setNames(strsplit(L$lookup$official_languages, " "), L$lookup$market)
  chart_similarity <- read_utf8(similarity_summary_path)
  chart_similarity$shared_official_language <- as.integer(mapply(
    function(a, b) length(intersect(official[[a]], official[[b]])) > 0, chart_similarity$country_a, chart_similarity$country_b))
  similarity_coverage <- if (file.exists(similarity_coverage_path)) read_utf8(similarity_coverage_path) else NULL
  sim_countries <- sort(unique(c(chart_similarity$country_a, chart_similarity$country_b)))
  sim_country_choices <- setNames(sim_countries, ko(sim_countries))
}

switch_row <- function(size, distance, region, language) {
  s <- L$switch
  s[s$control_size == size & s$control_distance == distance & s$control_region == region & s$control_language == language, , drop = FALSE][1, ]
}

# 지도에 방향 경로 한 개를 추가한다. arrow=TRUE이면 도착 지점에 화살표 표식을 둔다.
add_geo_route <- function(fig, source, target, color, width, opacity, hover, arrow = FALSE, dash = "solid", name = NULL) {
  fig %>% add_trace(
    inherit = FALSE,
    type = "scattergeo", mode = if (arrow) "lines+markers" else "lines",
    locations = unname(iso3_of[c(source, target)]), locationmode = "ISO-3",
    line = list(width = width, color = color, dash = dash), opacity = opacity,
    marker = if (arrow) list(size = c(8, 17), symbol = c("circle", "arrow"), angleref = "previous", color = color) else NULL,
    text = hover, hoverinfo = "text", name = if (is.null(name)) "" else name, showlegend = !is.null(name)
  )
}

# ---- Data 2 그림 함수 ------------------------------------------------------------------
# 출발 나라에서 도착 나라로 가는 선. 굵기 = 값, 색 = 같은 말 여부.
flow_map <- function(df, value, title, fmt_value) {
  fig <- plot_ly()
  vmax <- if (nrow(df)) max(df[[value]]) else 1
  legend_done <- c(FALSE, FALSE)
  for (i in seq_len(nrow(df))) {
    k <- df$shared_official_language[i] + 1
    fig <- add_geo_route(fig, df$source_market[i], df$target_market[i], LANG_COLORS[k], 1.5 + 6.5 * df[[value]][i] / vmax, 0.75,
                         sprintf("%s → %s<br>%s<br>%s", ko(df$source_market[i]), ko(df$target_market[i]), fmt_value(df[[value]][i]), LANG_NAMES[k]),
                         name = if (legend_done[k]) NULL else LANG_NAMES[k])
    legend_done[k] <- TRUE
  }
  if (nrow(df)) {
    fig <- fig %>%
      add_trace(inherit = FALSE, type = "scattergeo", mode = "markers+text", locations = I(unname(iso3_of[df$target_market])),
                locationmode = "ISO-3", text = I(ko(df$target_market)), textposition = "top center",
                marker = list(size = 7, color = I(LANG_COLORS[df$shared_official_language + 1])), hoverinfo = "skip", showlegend = FALSE) %>%
      add_trace(inherit = FALSE, type = "scattergeo", mode = "markers", locations = I(unname(iso3_of[df$source_market[1]])),
                locationmode = "ISO-3", marker = list(size = 13, color = "#222", symbol = "star"), hoverinfo = "skip", showlegend = FALSE)
  }
  fig %>% layout(title = title, geo = GEO_LAYOUT, margin = list(l = 0, r = 0, t = 45, b = 0),
                 legend = list(orientation = "h", y = -0.02, x = 0))
}

# 조건을 맞춘 뒤 남은 이주량과 노래 양. 선이 가파를수록 이주가 많은 곳에 노래도 많이 간다.
adjusted_scatter <- function(pts, slope, ranges, title) {
  fig <- plot_ly()
  for (sh in 0:1) {
    s <- pts[pts$shared == sh, , drop = FALSE]
    fig <- fig %>% add_trace(type = "scatter", mode = "markers", x = s$migration_adjusted_log1p, y = s$transitions_adjusted_log1p,
                             name = LANG_NAMES[sh + 1], marker = list(size = 4, color = LANG_COLORS[sh + 1], opacity = if (sh == 0) 0.35 else 0.6),
                             text = paste(ko(s$source_market), "→", ko(s$target_market)), hoverinfo = "text")
  }
  xbar <- mean(pts$migration_adjusted_log1p); ybar <- mean(pts$transitions_adjusted_log1p)
  xs <- ranges$x
  fig %>%
    add_trace(type = "scatter", mode = "lines", x = xs, y = ybar + slope * (xs - xbar), line = list(color = "#111", width = 3),
              name = "추세선", hoverinfo = "skip") %>%
    layout(title = title, margin = list(t = 60),
           xaxis = list(title = "이주한 사람 (조건을 맞춘 뒤) · 적음 → 많음", range = ranges$x, showticklabels = FALSE, zeroline = FALSE),
           yaxis = list(title = "이어진 노래 (조건을 맞춘 뒤) · 적음 → 많음", range = ranges$y, showticklabels = FALSE, zeroline = FALSE),
           legend = list(orientation = "h", y = 1.02, x = 0, yanchor = "bottom"))
}

ladder_chart <- function(current) {
  extra <- !current %in% LADDER_COMBOS
  ids <- c(LADDER_COMBOS, if (extra) current)
  d <- L$switch[match(ids, L$switch$combo_id), ]
  labels <- c(LADDER_LABELS, if (extra) "지금 고른 조건")
  mult <- d$transitions_multiplier_for_10x_migration
  plot_ly(y = factor(labels, levels = rev(labels)), x = mult - 1, base = 1, type = "bar", orientation = "h",
          marker = list(color = ifelse(d$combo_id == current, "#D9822B", "#C9CED6")),
          text = times(mult), textposition = "outside",
          hovertext = sprintf("맞춘 조건: %s<br>이주 10배 → 노래 %s", sub("공용어", "같은 말", d$controls_label), times(mult)), hoverinfo = "text") %>%
    layout(title = "조건을 하나씩 맞추면 (주황 = 지금)", xaxis = list(title = "이주가 10배 많을 때 노래는 몇 배?", range = c(1, 1.85)),
           yaxis = list(title = "", automargin = TRUE), margin = list(t = 60))
}

language_line_chart <- function(band) {
  b <- L$bins
  ref <- b[b$distance_band == "전체" & b$shared_official_language == 0, ]
  ref <- ref[order(ref$migration_quintile), ]
  ticks <- sprintf("%s<br>%s–%s명", MIGRATION_LEVELS[ref$migration_quintile], fmt_int(ref$migration_min), fmt_int(ref$migration_max))
  d <- b[b$distance_band == band, ]
  fig <- plot_ly()
  for (sh in 1:0) {
    s <- d[d$shared_official_language == sh, ]
    s <- s[order(s$migration_quintile), ]
    fig <- fig %>% add_trace(
      type = "scatter", mode = "lines+markers", x = s$migration_quintile, y = s$median_observed_expected,
      name = paste0(LANG_NAMES[sh + 1], "을 쓰는 나라쌍"), line = list(color = LANG_COLORS[sh + 1], width = 4),
      marker = list(size = 13, color = LANG_COLORS[sh + 1], opacity = ifelse(s$directed_pairs >= 20, 1, 0.3)),
      text = sprintf("가운데 값: 보통보다 %.1f배<br>나라쌍 %d개", s$median_observed_expected, s$directed_pairs), hoverinfo = "text")
  }
  fig %>% layout(title = paste0("사람이 많이 오갈수록 노래는? (거리: ", band, ")"), margin = list(t = 60),
                 xaxis = list(title = "두 나라 사이 이주한 사람 수", tickvals = 1:5, ticktext = ticks),
                 yaxis = list(title = "노래가 이어진 정도 (보통보다 몇 배)", range = c(0, 3)), shapes = list(dotted_hline(1)),
                 annotations = hline_note("보통만큼 (1배)"), legend = list(orientation = "h", y = 1.02, x = 0, yanchor = "bottom"))
}

heat_order <- function(grouping) {
  counts <- table(L$lookup[[grouping]])
  g <- if (grouping == "un_region") sort(names(counts)) else names(sort(counts, decreasing = TRUE))
  g <- c(setdiff(g, "기타"), intersect("기타", g))
  data.frame(group = g, n = as.integer(counts[g]), stringsAsFactors = FALSE)
}

# 클릭할 수 있도록 정사각형 점으로 그린 표. 색 = 보통보다 몇 배(1/8–8배에서 자름).
heat_figure <- function(h, flow, order, title, source) {
  d <- h[h$flow == flow & !is.na(h$ratio), ]
  lab <- setNames(sprintf("%s (%d)", region_ko(order$group), order$n), order$group)
  z <- pmin(pmax(log2(pmax(d$ratio, 1e-6)), -3), 3)
  txt <- ifelse(d$ratio < 0.1, "<0.1", ifelse(d$ratio < 10, sprintf("%.1f", d$ratio), sprintf("%.0f", d$ratio)))
  tcol <- ifelse(d$directed_pairs >= 10, ifelse(abs(z) >= 2, "#E8E8E8", "#111"), ifelse(abs(z) >= 2, "#CFCFCF", "#8A8A8A"))
  cats <- unname(lab[order$group])
  plot_ly(x = unname(lab[d$target_group]), y = unname(lab[d$source_group]), type = "scatter", mode = "markers+text", source = source,
          customdata = paste(d$source_group, d$target_group, sep = "|"),
          marker = list(symbol = "square", size = max(18, min(52, 380 %/% nrow(order))), color = z, cmin = -3, cmax = 3, showscale = TRUE,
                        colorscale = list(c(0, "#2166AC"), c(0.5, "#F7F7F7"), c(1, "#B2182B")),
                        colorbar = list(title = "보통보다", tickvals = -3:3, ticktext = c("1/8배", "1/4배", "1/2배", "1배", "2배", "4배", "8배"))),
          text = txt, textfont = list(size = 9, color = tcol),
          hovertext = sprintf("%s → %s<br>보통보다 %s배<br>나라쌍 %d개 (10개 미만은 흐린 글씨)", region_ko(d$source_group), region_ko(d$target_group), txt, d$directed_pairs),
          hoverinfo = "text") %>%
    layout(title = title, margin = list(t = 50),
           xaxis = list(title = "도착", categoryorder = "array", categoryarray = cats, tickangle = -40),
           yaxis = list(title = "출발", categoryorder = "array", categoryarray = rev(cats), automargin = TRUE)) %>%
    event_register("plotly_click")
}

route_table <- function(d) {
  data.frame(경로 = paste(ko(d$source_market), "→", ko(d$target_market)), `이어진 노래 (곡)` = d$chart_transition_tracks,
             `이주한 사람 (추정, 명)` = fmt_int(d$migration_flow_estimate), `보통보다 몇 배` = sprintf("%.1f", d$observed_expected_ratio),
             `같은 말?` = ifelse(d$shared_official_language == 1, "같음", "다름"), check.names = FALSE)
}

# 왼쪽 = 사람이 많이 가는 순서, 오른쪽 = 노래가 많이 가는 순서. 양쪽에 다 나온 나라는 선으로 잇는다.
rank_compare <- function(people, songs, right_label, right_title, origin) {
  both <- intersect(people$target_market, songs$target_market)
  fig <- plot_ly()
  for (t in both) {
    k <- people$shared_official_language[people$target_market == t][1] + 1
    fig <- fig %>% add_trace(type = "scatter", mode = "lines", x = c(0, 1), y = c(match(t, people$target_market), match(t, songs$target_market)) - 1,
                             line = list(color = LANG_COLORS[k], width = 3), opacity = 0.8, hoverinfo = "none", showlegend = FALSE)
  }
  side <- function(fig, x, df, labels, pos) {
    hit <- df$target_market %in% both
    fig %>% add_trace(type = "scatter", mode = "markers+text", x = rep(x, nrow(df)), y = seq_len(nrow(df)) - 1, text = labels, textposition = pos,
                      textfont = list(size = 14, color = LANG_COLORS[df$shared_official_language + 1]),
                      marker = list(size = ifelse(hit, 16, 10), color = LANG_COLORS[df$shared_official_language + 1], opacity = ifelse(hit, 1, 0.45)),
                      hoverinfo = "none", showlegend = FALSE)
  }
  fig <- side(fig, 0, people, sprintf("%s  %s명  %d", ko(people$target_market), fmt_int(people$migration_flow_estimate), seq_len(nrow(people))), "middle left")
  fig <- side(fig, 1, songs, sprintf("%d  %s  %s", seq_len(nrow(songs)), ko(songs$target_market), right_label), "middle right")
  for (sh in 1:0) fig <- fig %>% add_trace(type = "scatter", mode = "markers", x = NA, y = NA, marker = list(size = 12, color = LANG_COLORS[sh + 1]),
                                            name = paste0(ko(origin), if (sh == 1) "와 같은 말" else "와 다른 말"))
  n <- max(nrow(people), nrow(songs), 1)
  fig %>% layout(margin = list(l = 10, r = 10, t = 10, b = 10),
                 xaxis = list(visible = FALSE, range = c(-1.2, 2.2)), yaxis = list(visible = FALSE, range = c(n - 0.5, -1.4)),
                 legend = list(orientation = "h", y = -0.02, x = 0.5, xanchor = "center", yanchor = "top", font = list(size = 14)),
                 annotations = list(list(x = 0, y = -0.9, text = "<b>사람이 많이 이주한 순서</b>", showarrow = FALSE, xanchor = "right", font = list(size = 15)),
                                    list(x = 1, y = -0.9, text = paste0("<b>", right_title, "</b>"), showarrow = FALSE, xanchor = "left", font = list(size = 15))))
}

# 섹션 끝에서 다음 단계로 넘겨주는 한 줄
bridge <- function(text) div(class = "alert alert-success", style = "margin-top: 10px;", text)

# Data 2 화면: 보기 → 의심하기 → 발견 → 확인 → 비교 순서의 한 이야기
data2_ui <- function() {
  base <- switch_row(TRUE, TRUE, TRUE, FALSE)
  full <- switch_row(TRUE, TRUE, TRUE, TRUE)
  mult_diff <- 10^inter_row$slope_different_language
  mult_same <- 10^inter_row$slope_shared_language
  card <- function(title, value, note) column(4, wellPanel(h5(title), h3(value), p(class = "text-muted", note)))
  muted <- function(...) p(class = "text-muted", ...)
  tagList(
    h2("Data 2 · 노래는 사람을 따라갈까, 말을 따라갈까?"),
    muted(TXT_SAMPLE),
    div(class = "alert alert-info", TXT_MAIN),
    fluidRow(
      card("이주한 사람이 10배 많은 나라쌍이면, 노래는", times(base$transitions_multiplier_for_10x_migration), "나라 크기·거리·대륙을 맞춘 뒤"),
      card("같은 말을 쓰는지까지 맞추면", times(full$transitions_multiplier_for_10x_migration), "줄어든 만큼이 '같은 말' 몫"),
      card("이주 10배일 때 노래: 다른 말 / 같은 말", sprintf("%s / %s", times(mult_diff), times(mult_same)), "말이 다를 때 사람이 더 중요")
    ),
    tags$details(tags$summary("처음 보는 분을 위한 낱말 풀이"),
                 tags$ul(tags$li(strong("노래가 이어짐: "), TXT_TRANSITION_DEF), tags$li(strong("보통보다 몇 배: "), TXT_RATIO_DEF),
                         tags$li(strong("같은 말: "), TXT_LANG_DEF), tags$li(strong("조건을 맞춘다: "), TXT_CONTROL_DEF))),

    hr(),
    h3("① 사람이 가는 곳과 노래가 가는 곳은 같을까?"),
    muted("한 나라를 골라, 그 나라에서 사람이 많이 가는 곳(왼쪽)과 노래가 많이 가는 곳(오른쪽)을 나란히 봅니다. 주황 선은 같은 말, 파랑 선은 다른 말을 쓰는 나라입니다."),
    fluidRow(column(4, selectInput("flow_country", "출발 나라", choices = d2_market_choices, selected = "MX")),
             column(3, sliderInput("flow_top_n", "보여줄 나라 수", 3, 15, 8)),
             column(5, radioButtons("flow_song_metric", "노래 지도 기준",
                                    c("나라 크기에 비해 많이 간 곳" = "ratio", "곡 수가 많은 곳" = "count"), inline = TRUE))),
    fluidRow(column(6, plotlyOutput("flow_map_people", height = "400px")), column(6, plotlyOutput("flow_map_songs", height = "400px"))),
    uiOutput("flow_overlap_cards"),
    plotlyOutput("flow_rank_compare", height = "430px"),
    muted("양쪽에 다 나온 나라만 선으로 이었습니다. 선이 적을수록 사람이 가는 곳과 노래가 가는 곳이 다르다는 뜻입니다. ",
          "'보통보다 몇 배'는 두 나라 사이에 특별한 관계가 없었다면 이어졌을 곡 수와 비교한 값입니다(위 낱말 풀이 참고)."),
    fluidRow(column(7, plotlyOutput("origin_scatter", height = "440px")),
             column(5, selectInput("flow_target", "도착 나라", choices = NULL),
                    tableOutput("flow_route_table"), muted(textOutput("flow_route_langs", inline = TRUE)))),
    bridge("➜ 노래가 많이 가는 곳은 사람이 많이 가는 곳과 겹치기도 하지만, 같은 말을 쓰는 나라가 유난히 많습니다. 그렇다면 노래가 사람을 따라간 걸까요, 말을 따라간 걸까요? ②에서 따져 봅니다."),

    hr(),
    h3("② 사람 때문일까, 같은 말을 써서일까?"),
    muted("사람이 많이 오가는 나라끼리는 같은 말을 쓰는 경우가 많아서, 둘의 효과가 섞여 보입니다. 아래 스위치를 켜면 '같은 말' 조건이 같은 나라쌍끼리 비교한 결과로 바뀝니다."),
    checkboxInput("ctrl_language", strong("같은 말을 쓰는지도 맞춰서 비교하기"), FALSE),
    tags$details(tags$summary("다른 조건도 바꿔 보기 (기본: 나라 크기·거리·대륙 모두 맞춤)"),
                 fluidRow(column(4, checkboxInput("ctrl_size", "나라 크기", TRUE)), column(4, checkboxInput("ctrl_distance", "거리", TRUE)),
                          column(4, checkboxInput("ctrl_region", "같은 대륙", TRUE)))),
    uiOutput("switch_metrics"),
    fluidRow(column(7, plotlyOutput("switch_scatter", height = "460px")), column(5, plotlyOutput("switch_ladder", height = "460px"))),
    muted("스위치를 끈 상태에서는 주황 점(같은 말)이 위쪽에 몰려 있어 선이 가팔라 보입니다. 켜면 그 차이가 빠지면서 선이 눕지만, 평평해지지는 않습니다."),
    bridge("➜ 노래가 사람을 따라가는 것처럼 보였던 것의 절반쯤은 '같은 말' 때문이었습니다. 그래도 관계는 남습니다. 그럼 사람이 오가는 것은 언제 중요할까요? ③에서 같은 말 / 다른 말을 나눠 봅니다."),

    hr(),
    h3("③ 말이 다를 때는 사람이 다리가 될까?"),
    muted("나라쌍을 이주한 사람 수에 따라 다섯 묶음으로 나누고, 묶음마다 노래가 보통보다 몇 배 이어졌는지 가운데 값을 이었습니다."),
    radioButtons("lang_band", "거리를 나눠서 봐도 같을까?", c("전체", "가까움", "중간", "멂"), inline = TRUE),
    plotlyOutput("lang_line", height = "440px"),
    muted("흐린 점은 나라쌍이 20개 미만이라 덜 믿을 만한 값입니다."),
    tags$ul(
      tags$li(strong("주황 선(같은 말): "), "사람이 거의 오가지 않아도 노래가 보통보다 2배 안팎 이어집니다. 말이 통하면 사람 없이도 노래가 갑니다."),
      tags$li(strong("파랑 선(다른 말): "), "사람이 적으면 보통의 0.6배, 많으면 보통만큼(1배)까지 올라갑니다. 말이 다를 때는 사람이 오가는 만큼 노래가 더 건너갑니다."),
      tags$li(HTML(sprintf("조건을 모두 맞춰 계산하면, 이주가 10배일 때 노래는 다른 말 나라쌍 <b>%s</b>, 같은 말 나라쌍 <b>%s</b>입니다. 이 차이는 %s입니다.",
                           times(mult_diff), times(mult_same), plain_chance(inter_row$qap_two_sided_p))))),
    bridge("➜ 그런데 흔히 '가까운 대륙끼리 노래가 잘 통한다'고 생각합니다. 그것도 사실은 말 때문이었을까요? ④에서 확인합니다."),

    hr(),
    h3("④ '같은 대륙'이라서였을까, '같은 말'이라서였을까?"),
    muted("나라를 대륙별 또는 언어권별로 묶어, 묶음 사이에 사람(왼쪽)과 노래(오른쪽)가 보통보다 얼마나 많이 오갔는지 색으로 봅니다. 빨강 = 보통보다 많음, 파랑 = 적음."),
    fluidRow(column(6, radioButtons("heat_grouping", "묶는 기준", c("대륙별" = "un_region", "언어권별" = "language_bloc"), inline = TRUE)),
             column(6, checkboxInput("heat_exclude", "같은 말을 쓰는 나라쌍은 빼고 보기", FALSE))),
    fluidRow(column(6, plotlyOutput("heat_people", height = "460px")), column(6, plotlyOutput("heat_songs", height = "460px"))),
    muted("칸의 숫자는 '보통보다 몇 배'입니다. 괄호 안은 묶음에 든 나라 수, 흐린 글씨는 나라쌍이 10개 미만인 칸입니다. ",
          "언어권은 여러 나라가 함께 쓰는 공식 언어로 묶었고, 그런 언어가 없는 나라(한국·일본 등)는 '기타'입니다."),
    tags$ul(
      tags$li(strong("대륙별"), "에서 아메리카→아메리카 노래 칸은 1.8배입니다. 그런데 ", strong("같은 말 쌍을 빼면 0.6배로 떨어집니다."),
              " 같은 대륙이라서가 아니라 스페인어를 같이 써서였습니다."),
      tags$li(strong("언어권별"), "로 바꾸면 같은 언어권끼리(대각선 칸)가 사람·노래 모두 빨갛습니다.")),
    uiOutput("heat_cell_ui"),
    bridge("➜ 노래가 한 나라씩 건너가는 길에는 말과 사람이 함께 작용했습니다. 마지막으로, 나라의 차트 전체가 닮는 것도 같은 이유일까요? ⑤에서 비교합니다."),

    hr(),
    h3("⑤ 차트 전체가 닮는 것도 사람 때문일까?"),
    muted(sprintf(paste0("이번에는 순서가 아니라, 같은 달 두 나라 차트에 오른 곡이 얼마나 겹치는지 봅니다 (%s). ",
                         "한 나라 차트에는 한 달에 보통 320곡 안팎이 오릅니다(매일 바뀌는 Top 200을 한 달 동안 모은 곡). 겹치는 비율은 두 나라 차트 곡을 합친 것 중 양쪽 모두에 있는 곡의 비율입니다."), TXT_SIMILARITY_SAMPLE)),
    radioButtons("similarity_measure", "전 세계 공통 히트곡", c("포함" = "incl", "빼고 보기 (한 달에 절반 넘는 나라 차트에 오른 곡 제외)" = "ex"), inline = TRUE),
    fluidRow(column(5, plotlyOutput("sim_medians", height = "380px")), column(7, plotlyOutput("sim_ladder", height = "380px"))),
    p("같은 말을 쓰는 나라끼리는 한 달에 약 171곡, 다른 말끼리는 약 61곡이 겹칩니다. 반면 사람이 오가는 정도는 거리·대륙·같은 말을 맞추면 차트 겹침과 ", strong("관계가 없어집니다."),
      " 사람의 흔적은 차트 전체가 아니라, 곡이 나라를 하나씩 건너가는 길(①–④)에서만 보입니다."),
    fluidRow(column(6, selectInput("chart_similarity_country", "나라를 고르면 차트가 많이 겹치는 나라를 보여줍니다",
                                   sim_country_choices, selected = if ("MX" %in% sim_countries) "MX" else sim_countries[1])),
             column(6, sliderInput("similarity_top_n", "보여줄 나라 수", 5, 25, 12))),
    plotlyOutput("sim_map", height = "460px"),
    tableOutput("sim_table"),
    muted("곡 수는 공통 히트곡을 포함한 기준입니다. 차트 곡 수는 한 달 동안 그 나라 차트에 오른 서로 다른 곡 수의 평균입니다."),
    muted(textOutput("sim_excluded", inline = TRUE)),

    hr(),
    tags$details(
      tags$summary(strong("더 확인한 것: 큰 히트곡만의 이야기일까? 늦게 차트가 생긴 나라 때문은 아닐까?")),
      h4("큰 히트곡만의 이야기일까?"),
      plotlyOutput("stream_bars", height = "380px"),
      muted(textOutput("stream_note", inline = TRUE)),
      h4("늦게 차트가 생긴 나라 때문은 아닐까?"),
      tableOutput("robust_table"),
      muted("해마다 따로 계산해도 2017–2022년 6년 모두 같은 방향의 관계가 나왔습니다. 예전에 '2017–18년에는 관계가 약했다'처럼 보였던 것은 아직 차트가 없던 나라를 0으로 넣어서 생긴 착시였습니다."),
      h4("한계"),
      tags$ul(lapply(c(TXT_LIMITS, TXT_CAUSAL), tags$li))
    ),
    tags$details(
      tags$summary(strong("통계를 아는 사람용: 자세한 숫자와 방법")),
      tags$ul(lapply(TXT_STATS, tags$li)),
      tableOutput("stats_switch_table"),
      muted(sprintf("상호작용(이주×공용어): 기울기 다른 말 %.3f, 같은 말 %.3f, 상호작용 계수 %.3f, p=%s.",
                    inter_row$slope_different_language, inter_row$slope_shared_language, inter_row$interaction_coefficient, fmt_p(inter_row$qap_two_sided_p))),
      tableOutput("stats_sim_table"),
      tableOutput("annual_table")
    )
  )
}

# Data 1 화면과 서버 코드는 data1_story.R에 따로 있다 (Data 2 도우미 함수를 함께 쓴다).
source("data1_research.R", local = TRUE, encoding = "UTF-8")

# ---- 5. UI: 사용자가 보는 화면 ---------------------------------------------
# UI에서 만든 id는 server의 input$id 또는 output$id와 연결된다.
# 예: sliderInput("K", ...)의 값은 server에서 input$K로 읽는다.
# navbarPage()는 탭 메뉴를 만들고 tabPanel()은 각 탭의 화면을 정의한다.
# fluidRow()는 가로 행, column()은 12칸 중 사용할 폭을 지정한다.
# h2/h3/h4는 제목, p는 문단, strong은 굵은 글씨를 만든다.
# plotOutput/tableOutput/textOutput/uiOutput은 같은 id의 서버 출력을 표시할 자리이다.
# selectInput은 단일 선택, checkboxGroupInput은 복수 선택, sliderInput은 숫자 선택이다.
ui <- navbarPage(
  team_name,
  windowTitle = paste(team_name, "- PCA Shoe Search"),
  header = tags$head(
    tags$style(HTML(".tab-content p { font-size: 16px; line-height: 1.5; }"))
  ),

  # PCA를 하나의 최상위 탭으로 묶고 세 가지 shoe 탐색 화면을 안쪽 탭으로 둔다.
  tabPanel(
    "PCA",
    tabsetPanel(
  tabPanel(
    "Shoe Search",
    h2("Find a similar shoe"),
    p("Choose a photo. Distances use its first K principal-component scores."),
    fluidRow(
      column(
        3,
        # src 값에 따라 catalogue/selfcheck/upload 입력 중 하나만 화면에 보여준다.
        radioButtons(
          "src", "Photo source",
          c("Catalogue" = "catalogue", "Self-check" = "selfcheck", "Upload" = "upload")
        ),
        conditionalPanel(
          "input.src == 'catalogue'",
          # 카탈로그에서 검색할 사진 번호를 1~2000 범위로 입력한다.
          numericInput("cat_id", "Catalogue id", 1, 1, 2000)
        ),
        conditionalPanel(
          "input.src == 'selfcheck'",
          selectInput("sc_file", "Self-check photo", selfcheck_labels$photo)
        ),
        conditionalPanel(
          "input.src == 'upload'",
          # 업로드 사진을 선택한다. 표시 형식 제한 외에 서버에서도 확장자를 검사한다.
          fileInput("photo", "Upload JPG or PNG", accept = c(".jpg", ".jpeg", ".png")),
          # 알고 있는 실제 종류를 선택해 정오답을 확인한다. Unknown이면 평가하지 않는다.
          selectInput("upload_label", "Actual category (optional)", c("Unknown" = "", categories))
        ),
        # 거리 계산과 복원에 사용할 PC 개수를 1~100에서 선택하며 초기값은 DEFAULT_K이다.
        sliderInput("K", "Number of PCs (K)", 1, max_pcs, DEFAULT_K)
      ),
      column(
        9,
        # textOutput, plotOutput, tableOutput의 id는 server의 output$id와 연결된다.
        h3(textOutput("prediction_card")),
        h3("Photo, average, reconstruction, and best match"),
        plotOutput("search_images", height = 280),
        h3("Top 5 shoe images"),
        plotOutput("top5_images", height = 260),
        # 아래 두 표를 좌우로 나누어 빈 공간 없이 균형 있게 배치한다.
        fluidRow(
          column(
            6,
            h3("Top 5 details"),
            tableOutput("top5")
          ),
          column(
            6,
            h3("Category votes"),
            tableOutput("category_votes")
          )
        ),
        textOutput("vote_explanation")
      )
    )
  ),

  # [탭 2] 검색에 사용한 PCA 과정을 단계별 그래프로 설명한다.
  tabPanel(
    "Explain PCA",
    h2("How PCA finds the closest shoe"),
    p("This tab uses the photo and K selected in Shoe Search."),
    fluidRow(
      column(
        6,
        h3("Step 1. Average shoe"),
        p("Pixel-wise mean of all 2,000 images."),
        plotOutput("mean_plot", height = 300)
      ),
      column(
        6,
        h3("Step 2. Photo minus average"),
        p("Dark and light shades are deviations in opposite directions."),
        plotOutput("difference_plot", height = 300)
      )
    ),
    h3("Step 3. PC1-PC2 score map"),
    p("The selected photo is the black star."),
    plotOutput("score_map", height = 520),
    fluidRow(
      column(4, h3("Step 4. Eigenshoes"),
             # 앞에서부터 보여줄 eigenshoe 개수만 조절한다. 검색에 쓰는 K와는 별개이다.
             sliderInput("n_eigenshoes", "Number to display", 2, 12, 6))
    ),
    plotOutput("eigenshoes", height = 520),
    h3("Step 5. First K scores"),
    plotOutput("score_bars", height = 360),
    h3("Step 6. Rebuild with several K values"),
    plotOutput("rebuild_plot", height = 470),
    h3("Step 7. Cumulative explained variance across all 2,000 catalogue images"),
    fluidRow(
      column(
        4,
        # Shoe Search의 K와 동기화되어 어느 탭에서든 같은 값을 조절한다.
        sliderInput("K_explain", "Number of PCs (K)", 1, max_pcs, DEFAULT_K)
      )
    ),
    textOutput("variance_summary"),
    plotOutput("cumulative_variance", height = 360)
  ),

  # [탭 3] 카탈로그 밖에서 직접 촬영한 팀 신발로 일반화 성능을 확인한다.
  tabPanel(
    "Our Shoes",
    h2("Can the model recognize our real shoes?"),
    fluidRow(
      column(
        4,
        selectInput(
          "our_file", "Choose a team photo",
          setNames(our_info$file, paste(our_info$member, our_info$category, sep = " - "))
        ),
        h3(textOutput("our_status"))
      ),
      column(
        4,
        sliderInput("K_our", "Number of PCs (K)", 1, max_pcs, DEFAULT_K)
      )
    ),
    # Shoe Search와 같은 네 패널로 선택 사진부터 Best match까지 비교한다.
    h3("Photo, average, reconstruction, and best match"),
    plotOutput("our_match_plot", height = 300),
    h3("Top 5"),
    tableOutput("our_top5"),
    h3("Team photo classification accuracy by K"),
    p(sprintf("Each point shows the percentage of our 12 labelled shoe photos classified correctly at that K. The dashed line marks the default K = %d.", DEFAULT_K)),
    textOutput("our_k_accuracy_summary"),
    plotOutput("our_k_accuracy_plot", height = 360),
    # 전체 팀 사진 결과는 선택 사진의 상세 결과 아래, 탭 맨 밑에 표시한다.
    h3("All team shoe results"),
    # 전체 팀 사진의 정확도도 갤러리와 함께 표시한다.
    h4(textOutput("team_accuracy")),
    p("Red = Incorrect | Green = Correct."),
    plotOutput("our_gallery", height = 620)
  )
    )
  ),
  # [최상위 탭 2] Data 1: 오래 남는 곡과 멀리 퍼지는 곡은 다를까? (data1_story.R)
  tabPanel(
    "Data 1 · Stay or Spread",
    data1_ui()
  ),

  # [최상위 탭 3] Data 2: 노래는 사람을 따라갈까, 말을 따라갈까?
  tabPanel(
    "Data 2 · Migration & Language",
    if (lang_ready) data2_ui() else tagList(
      h3("Data 2 결과 파일을 찾을 수 없습니다."),
      p("analysis_data/02_derived/migration_network/language_analysis/의 CSV와 chart_similarity/country_pair_chart_similarity_summary.csv가 필요합니다.")),
    hr(),
    p(class = "text-muted", paste("Data 1은 곡과 나라별 차트, Data 2는 나라쌍(노래가 이어진 길 4,830쌍, 차트 겹침 1,540쌍)을 봅니다.", TXT_CAUSAL))
  ),

  # [최상위 탭 4] AI 사용 내역, 윤리 문구, 팀원별 성찰을 표시한다.
  tabPanel(
    "AI",
    h2("AI disclosure and reflection"),
    h3("Ethics statement"),
    p("We understand the rules on data and AI use for this project, including following the license and privacy rules of every dataset we used, understanding all of our code, and knowing that presenting AI output as our own work may be academic misconduct. We certify that we have followed all of them. Any violation is our responsibility, and we agree to receive an F in this course if we have not."),
    # 설정에 적힌 팀원 이름을 쉼표로 이어 서명란에 표시한다.
    p(strong("Signed: "), paste(team_members, collapse = ", ")),
    h3("What AI did and what we did"),
    tableOutput("ai_table"),
    h3("Reflection"),
    p("The app was developed collaboratively through continuous team feedback and revision. During the second feedback stage, we discussed ideas in real-time meetings, divided the agreed changes among team members, and reviewed the updated results together."),
    tableOutput("ai_reflection")
  )
)

# Shared Data1-style presentation; original controls and server remain unchanged.
source("prism_ui.R", local = TRUE, encoding = "UTF-8")
ui <- prism_style_ui(ui)

# ---- 6. Server: 입력이 바뀔 때 계산하고 화면을 갱신 -------------------------
# Shiny의 핵심 흐름:
# input 변경 -> selected() -> selected_x() -> result() -> 여러 output 자동 갱신
# input은 선택값, output은 화면에 보낼 결과, session은 현재 접속 세션이다.
# renderText/renderTable/renderPlot/renderUI는 각각 글·표·그림·HTML 출력을 만든다.
# req()는 입력 준비를 기다리고 validate(need())는 조건에 맞지 않을 때 안내를 표시한다.
# par(mfrow=...)는 그림 칸 수, mar는 여백, res는 출력 이미지 해상도이다.
# ggplot의 aes()는 축·색상 매핑, geom은 그림 요소, labs는 이름, theme은 모양을 정한다.
server <- function(input, output, session) {

  # 각 탭의 K 슬라이더를 동기화해 어느 탭에서 바꿔도 같은 K를 사용한다.
  observeEvent(input$K, {
    req(input$K_explain, input$K_our)
    if (as.integer(input$K_explain) != as.integer(input$K)) {
      updateSliderInput(session, "K_explain", value = input$K)
    }
    if (as.integer(input$K_our) != as.integer(input$K)) {
      updateSliderInput(session, "K_our", value = input$K)
    }
  })

  observeEvent(input$K_explain, {
    req(input$K)
    if (as.integer(input$K) != as.integer(input$K_explain)) {
      updateSliderInput(session, "K", value = input$K_explain)
    }
  })

  observeEvent(input$K_our, {
    req(input$K)
    if (as.integer(input$K) != as.integer(input$K_our)) {
      updateSliderInput(session, "K", value = input$K_our)
    }
  })

  # 사용자가 고른 사진의 경로, 실제 라벨, 제외할 id, 표시 이름을 통일된 list로 만든다.
  # reactive() 안에서 읽은 input이 바뀌면 이 코드가 자동으로 다시 실행된다.
  selected <- reactive({
    if (input$src == "catalogue") {
      # 카탈로그 id가 유효한지 검사하고 metadata에서 해당 행을 찾는다.
      id <- as.integer(input$cat_id)
      # need()의 조건을 만족하지 않으면 해당 출력 계산을 멈추고 안내를 표시한다.
      validate(need(!is.na(id) && id >= 1 && id <= 2000, "Choose id 1-2000."))
      row <- match(id, metadata$id)
      list(path = catalog_paths[row], label = metadata$category[row], exclude = id,
           name = sprintf("Catalogue %04d", id))
    } else if (input$src == "selfcheck") {
      # labels.csv에서 선택한 self-check 사진의 정답 카테고리를 찾는다.
      row <- match(input$sc_file, selfcheck_labels$photo)
      path <- file.path(selfcheck_dir, input$sc_file)
      # need()의 조건을 만족하지 않으면 해당 출력 계산을 멈추고 안내를 표시한다.
      validate(need(file.exists(path), "Self-check image not found."))
      list(path = path, label = selfcheck_labels$category[row], exclude = NA_integer_, name = input$sc_file)
    } else {
      # Upload를 선택한 직후에는 아직 파일이 없으므로 NULL을 반환한다.
      # 아래 반응형 계산들은 NULL을 확인하고 사진이 준비될 때까지 조용히 기다린다.
      if (is.null(input$photo)) return(NULL)

      # 파일이 선택되면 허용된 이미지 확장자인지 검사한다.
      # need()의 조건을 만족하지 않으면 해당 출력 계산을 멈추고 안내를 표시한다.
      validate(need(tolower(tools::file_ext(input$photo$name)) %in% c("jpg", "jpeg", "png"), "Upload JPG or PNG."))
      label <- if (nzchar(input$upload_label)) input$upload_label else NA_character_
      list(path = input$photo$datapath, label = label, exclude = NA_integer_, name = input$photo$name)
    }
  })

  # 선택 정보가 있을 때만 사진을 4,096개 픽셀 벡터로 변환한다.
  selected_x <- reactive({
    info <- selected()
    req(!is.null(info))
    read_shoe(info$path)
  })

  # 현재 K로 Top 5, 예측, 정답 여부를 한 번 계산해 여러 output에서 공유한다.
  result <- reactive({
    info <- selected()
    req(!is.null(info))
    find_matches(selected_x(), input$K, info$exclude, info$label)
  })

  # textOutput("prediction_card") 자리에 사진 이름, 예측, 정답 여부를 한 줄로 표시한다.
  output$prediction_card <- renderText({
    info <- selected()
    if (is.null(info)) {
      return("Please select a JPG or PNG image.")
    }

    r <- result()
    status <- if (is.na(r$correct)) {
      "Actual category is unknown"
    } else if (r$correct) {
      "Correct prediction"
    } else {
      paste("Incorrect - actual:", info$label)
    }
    paste(info$name, "| Prediction:", r$prediction, "|", status)
  })

  # 선택 사진, 평균, K개 PC 복원 사진, 가장 가까운 사진을 한 줄에 그린다.
  output$search_images <- renderPlot({
    x <- selected_x()
    r <- result()
    old <- par(mfrow = c(1, 4), mar = c(1, 1, 3, 1))
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))
    plot_shoe(x, "Selected photo")
    plot_shoe(catalog$mean, "Average shoe")
    plot_shoe(reconstruct(x, input$K), sprintf("Rebuilt (K=%d)", input$K))
    plot_shoe(read_shoe(r$top$path[1]), sprintf("Best: %04d (%s)", r$top$id[1], r$top$category[1]))
  }, res = 110)

  # 가장 가까운 신발 5개를 순서대로 보여준다.
  # 각 이미지 제목에는 순위, id, 카테고리, PCA 거리를 함께 표시한다.
  output$top5_images <- renderPlot({
    top <- result()$top
    old <- par(mfrow = c(1, 5), mar = c(1, 1, 6, 1), cex.main = 1.25)
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))

    for (i in 1:5) {
      image_title <- sprintf(
        "Rank %d: %04d\n%s\nDistance: %.3f",
        i, top$id[i], top$category[i], top$distance[i]
      )
      plot_shoe(read_shoe(top$path[i]), image_title)
    }
  }, res = 110)

  # Top 5 결과에서 화면에 필요한 id/category/distance만 일반 Shiny 표로 보여준다.
  output$top5 <- renderTable({
    shown <- result()$top[, c("id", "category", "distance")]
    # 거리순으로 정렬된 Top 5에 1~5위 순위 열을 추가한다.
    shown <- cbind(Rank = 1:5, shown)
    # 표시용 거리만 소수 셋째 자리까지 반올림하며 검색 순서에는 영향을 주지 않는다.
    shown$distance <- round(shown$distance, 3)
    shown
  }, striped = TRUE, spacing = "xs", width = "100%", rownames = FALSE)

  # Top 5 안에서 각 카테고리가 받은 표의 수를 보여준다.
  # 최종 예측은 이 표에서 가장 많은 표를 받은 카테고리이다.
  output$category_votes <- renderTable({
    vote_table <- data.frame(
      Category = categories,
      Votes = as.integer(result()$votes),
      Selected = ifelse(categories == result()$prediction, "Predicted category", "")
    )
    vote_table
  }, striped = TRUE, spacing = "xs", width = "100%", rownames = FALSE)

  # 동률인 경우에만 처리 기준을 표시하고, 일반 득표 안내 문장은 생략한다.
  output$vote_explanation <- renderText({
    r <- result()
    counts <- table(r$top$category)
    # 가장 많은 표를 받은 카테고리를 모두 찾는다. 동률이면 여러 개가 남는다.
    tied <- names(counts)[counts == max(counts)]
    if (length(tied) > 1) {
      sprintf(
        "Tie: %s each received %d votes. %s was selected because its closest photo ranks highest among the tied categories.",
        paste(tied, collapse = ", "), max(counts), r$prediction
      )
    } else {
      ""
    }
  })

  # ---- Explain PCA 탭의 출력 -----------------------------------------------
  # 전체 카탈로그의 픽셀별 평균 신발이다.
  output$mean_plot <- renderPlot({
    old <- par(mar = c(1, 1, 3, 1))
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))
    plot_shoe(catalog$mean, "Mean of 2,000 images")
  }, res = 110)
  output$difference_plot <- renderPlot({
    # 선택 사진 - 평균 신발: 선택 사진이 평균에서 어느 방향으로 다른지 보여준다.
    old <- par(mar = c(1, 1, 3, 1))
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))
    plot_shoe(selected_x() - catalog$mean, "Selected - average", TRUE)
  }, res = 110)

  # 카탈로그를 PC1-PC2 평면에 그리고 선택 사진을 별표로 표시한다.
  output$score_map <- renderPlot({
    # 업로드 사진이 아직 없으면 행렬 계산을 시작하지 않고 조용히 기다린다.
    req(!is.null(selected()))
    q <- query_scores(selected_x(), 2)
    d <- data.frame(PC1 = catalog$scores[, 1], PC2 = catalog$scores[, 2], Category = catalog$metadata$category)
    p <- ggplot(d, aes(PC1, PC2, color = Category)) + geom_point(alpha = .55, size = 1.7) +
      geom_point(data = data.frame(PC1 = q[1], PC2 = q[2]), aes(PC1, PC2), inherit.aes = FALSE,
                 shape = 8, size = 6, stroke = 1.4) +
      labs(x = sprintf("PC1 (%.1f%%)", 100 * catalog$explained[1]), y = sprintf("PC2 (%.1f%%)", 100 * catalog$explained[2]))
    print(p)
  }, res = 110)

  # rotation의 각 열을 64 x 64로 바꾸어 eigenshoe로 그린다.
  # eigenshoe는 해당 PC가 이미지의 어떤 변화를 포착하는지 보여준다.
  output$eigenshoes <- renderPlot({
    n <- input$n_eigenshoes
    # 한 줄에 최대 네 개의 이미지를 배치한다.
    cols <- min(4, n)
    old <- par(mfrow = c(ceiling(n / cols), cols), mar = c(1, 1, 3, 1))
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))
    for (i in seq_len(n)) {
      plot_shoe(
        catalog$rotation[, i],
        sprintf("PC%d (%.2f%%)", i, 100 * catalog$explained[i]),
        TRUE
      )
    }
  }, res = 110)

  # 선택 사진의 첫 K개 PCA 점수를 막대그래프로 표시한다.
  # 이 K개 숫자가 실제 거리 계산에 사용된다.
  output$score_bars <- renderPlot({
    # 업로드 사진이 아직 없으면 PCA 점수를 계산하지 않는다.
    req(!is.null(selected()))
    z <- query_scores(selected_x(), input$K)
    d <- data.frame(PC = seq_along(z), Score = z, Direction = ifelse(z >= 0, "Positive", "Negative"))
    print(ggplot(d, aes(PC, Score, fill = Direction)) + geom_col(width = .82) +
      geom_hline(yintercept = 0) +
      labs(x = "Principal component", y = "Score"))
  }, res = 110)

  # 서로 다른 K로 복원한 사진을 비교해 K의 영향을 시각화한다.
  output$rebuild_plot <- renderPlot({
    x <- selected_x()
    # 작은 K부터 최대 K까지 넓게 비교하고, 기본 K와 현재 선택값도 포함한다.
    ks <- unique(sort(c(1L, 10L, 25L, DEFAULT_K, 70L, 100L, as.integer(input$K))))
    # 계산해 둔 최대 PC 개수를 넘는 비교값은 제외한다.
    ks <- ks[ks <= max_pcs]
    # 원본 이미지 한 칸과 K별 복원 이미지 칸 수를 합한다.
    panels <- length(ks) + 1
    # 한 줄에 최대 네 개의 이미지를 배치한다.
    cols <- min(4, panels)
    old <- par(mfrow = c(ceiling(panels / cols), cols), mar = c(1, 1, 3, 1))
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))
    plot_shoe(x, "Original")
    for (k in ks) {
      plot_shoe(reconstruct(x, k), sprintf("K=%d", k))
    }
  }, res = 110)

  # 전체 픽셀의 총분산을 기준으로 하며, 저장한 PC 100개끼리 재정규화하지 않는다.
  # 전체 분산 대비 PC별 비율을 누적하고, 선택한 K의 위치를 강조한다.
  output$variance_summary <- renderText({
    # 슬라이더의 K값이 준비된 뒤 계산한다.
    req(input$K)
    # PC1부터 각 PC까지 설명 분산을 차례대로 더한다.
    cumulative <- cumsum(catalog$explained)
    sprintf("K = %d: cumulative explained variance = %.2f%%", input$K, 100 * cumulative[input$K])
  })

  # 선택한 K와 관계없이 전체 100개 PC의 누적 곡선을 그리고 현재 위치를 강조한다.
  output$cumulative_variance <- renderPlot({
    # 슬라이더의 K값이 준비된 뒤 계산한다.
    req(input$K)
    # 가로축의 PC 개수와 세로축의 누적 설명 분산을 표로 만든다.
    d <- data.frame(K = seq_along(catalog$explained), Variance = cumsum(catalog$explained))
    k <- as.integer(input$K)
    # 현재 K까지 누적한 설명 분산 비율 하나를 선택한다.
    fraction <- d$Variance[k]
    # 선택한 K 외에 표시할 기본 가로축 눈금이다.
    regular_ticks <- c(20, 40, 60, 80)
    # 현재 K와 8 미만으로 가까운 기본 눈금을 빼서 글자가 겹치지 않게 한다.
    ticks <- sort(unique(c(1, max_pcs, k, regular_ticks[abs(regular_ticks - k) >= 8])))
    print(
      ggplot(d, aes(K, Variance)) +
        geom_line(colour = "#3478A5", linewidth = 1) +
        # 현재 선택한 K의 위치에 세로 안내선을 그린다.
        geom_vline(xintercept = k, linetype = "dashed", colour = "#B64B24") +
        # 현재 K의 누적 설명 분산 높이에 가로 안내선을 그린다.
        geom_hline(yintercept = fraction, linetype = "dotted", colour = "#B64B24") +
        # 현재 K와 누적 비율이 만나는 지점을 점으로 표시한다.
        annotate("point", x = k, y = fraction, colour = "#B64B24", size = 3) +
        # 현재 K와 백분율을 점 위에 표시하되 그래프 위쪽을 넘지 않도록 위치를 제한한다.
        annotate("label", x = k, y = min(0.96, fraction + 0.09),
                 label = sprintf("K = %d | %.2f%%", k, 100 * fraction),
                 # 큰 K에서는 라벨을 왼쪽으로 펼쳐 오른쪽 경계를 벗어나지 않게 한다.
                 hjust = if (k > max_pcs / 2) 1 else 0, colour = "#B64B24") +
        # 계산한 PC 범위 안에서 가로축 눈금을 표시한다.
        scale_x_continuous(limits = c(1, max_pcs), breaks = ticks) +
        # 전체 분산 기준인 0~100% 범위를 유지한다. PC100에서 100%가 되도록 바꾸지 않는다.
        scale_y_continuous(limits = c(0, 1), labels = scales::percent_format(accuracy = 1)) +
        labs(x = "Number of principal components (K)", y = "Cumulative explained variance") +
        theme_minimal(base_size = 12)
    )
  }, res = 110)

  # ---- Our Shoes 탭의 반응형 계산과 출력 ----------------------------------
  # 라벨이 있는 팀 사진 전체에 대해 K=1~100 각각의 정답 수와 정확도를 계산한다.
  our_k_accuracy <- reactive({
    labelled <- our_info[!is.na(our_info$category), , drop = FALSE]
    validate(need(nrow(labelled) > 0, "No labelled team photos yet."))

    correct <- matrix(FALSE, nrow = nrow(labelled), ncol = max_pcs)
    catalogue_scores <- catalog$scores[, seq_len(max_pcs), drop = FALSE]

    withProgress(message = "Evaluating all Our Shoes photos for K = 1–100", value = 0, {
      for (i in seq_len(nrow(labelled))) {
        x <- read_shoe(labelled$path[i])
        query <- query_scores(x, max_pcs)
        # 각 주성분의 제곱 차이를 누적해 모든 K의 거리를 한 번에 만든다.
        differences <- sweep(catalogue_scores, 2, query, "-")
        cumulative_squared_distance <- t(apply(differences^2, 1, cumsum))

        for (k in seq_len(max_pcs)) {
          # 제곱 거리의 순서는 거리의 순서와 같으므로 제곱근 계산은 생략한다.
          top_rows <- order(cumulative_squared_distance[, k])[1:5]
          top_categories <- catalog$metadata$category[top_rows]
          votes <- table(factor(top_categories, levels = categories))
          tied_categories <- names(votes)[votes == max(votes)]
          prediction <- top_categories[which(top_categories %in% tied_categories)[1]]
          correct[i, k] <- identical(prediction, labelled$category[i])
        }
        incProgress(1 / nrow(labelled))
      }
    })

    correct_n <- colSums(correct)
    data.frame(
      K = seq_len(max_pcs),
      Correct = as.integer(correct_n),
      Total = nrow(labelled),
      Accuracy = correct_n / nrow(labelled)
    )
  })

  output$our_k_accuracy_summary <- renderText({
    d <- our_k_accuracy()
    default <- d[d$K == DEFAULT_K, ]
    best_accuracy <- max(d$Accuracy)
    best_k <- d$K[d$Accuracy == best_accuracy]
    sprintf(
      "Across %d team photos: K = %d classified %d/%d correctly (%.1f%%). Highest accuracy: %.1f%% at K = %s.",
      default$Total, DEFAULT_K, default$Correct, default$Total,
      100 * default$Accuracy, 100 * best_accuracy, paste(best_k, collapse = ", ")
    )
  })

  output$our_k_accuracy_plot <- renderPlot({
    d <- our_k_accuracy()
    default <- d[d$K == DEFAULT_K, ]
    print(
      ggplot(d, aes(K, Accuracy)) +
        geom_line(colour = "#3478A5", linewidth = 1) +
        geom_point(colour = "#3478A5", size = 1.8) +
        geom_vline(xintercept = DEFAULT_K, linetype = "dashed", colour = "#B64B24") +
        geom_point(data = default, colour = "#B64B24", size = 3) +
        scale_x_continuous(limits = c(1, max_pcs), breaks = c(1, 20, 40, 60, 80, 100)) +
        scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
        labs(x = "Number of principal components (K)",
             y = "Accuracy across all team photos",
             caption = sprintf("Dashed line and orange point: default K = %d", DEFAULT_K)) +
        theme_minimal(base_size = 12)
    )
  }, res = 110)

  # 선택한 팀 사진에 해당하는 our_info 한 행을 반환한다.
  our_selected <- reactive({
    # need()의 조건을 만족하지 않으면 해당 출력 계산을 멈추고 안내를 표시한다.
    validate(need(nrow(our_info) > 0, "Add team photos to our_shoes/ and restart."))
    row <- match(input$our_file, our_info$file)
    # need()의 조건을 만족하지 않으면 해당 출력 계산을 멈추고 안내를 표시한다.
    validate(need(!is.na(row), "Choose a team photo."))
    our_info[row, , drop = FALSE]
  })

  # 같은 사진을 여러 번 읽고 검색하지 않도록 정보, 픽셀, 결과를 한 번에 묶는다.
  our_bundle <- reactive({
    info <- our_selected()
    x <- read_shoe(info$path)
    list(info = info, x = x, result = find_matches(x, input$K, true_label = info$category))
  })

  # 카테고리가 파일명에 적힌 팀 사진을 현재 K로 하나씩 예측한다.
  # 같은 결과를 정확도 문장과 전체 결과 표에서 함께 사용한다.
  team_results <- reactive({
    # 파일명에서 올바른 정답 종류를 얻은 팀 사진만 평가한다.
    labelled <- our_info[!is.na(our_info$category), , drop = FALSE]
    # need()의 조건을 만족하지 않으면 해당 출력 계산을 멈추고 안내를 표시한다.
    validate(need(nrow(labelled) > 0, "No labelled team photos yet."))

    # 각 사진에 같은 전처리와 검색을 적용해 사진별 예측 결과를 만든다.
    rows <- lapply(seq_len(nrow(labelled)), function(i) {
      x <- read_shoe(labelled$path[i])
      # 현재 K로 Top 5를 검색하고 실제 종류와 예측을 비교한다.
      match_result <- find_matches(x, input$K, true_label = labelled$category[i])

      data.frame(
        Photo = labelled$file[i],
        Actual = labelled$category[i],
        Predicted = match_result$prediction,
        # 명확히 TRUE일 때만 정답으로 기록하고 나머지는 오답으로 기록한다.
        Result = if (isTRUE(match_result$correct)) "Correct" else "Incorrect",
        # 문자열을 factor로 자동 변환하지 않고 문자형 그대로 보관한다.
        stringsAsFactors = FALSE
      )
    })

    # 사진별 한 행짜리 표들을 위아래로 이어 전체 평가표를 만든다.
    do.call(rbind, rows)
  })

  # 맞힌 사진 수, 전체 사진 수, 백분율을 화면 상단에 한 줄로 표시한다.
  output$team_accuracy <- renderText({
    results <- team_results()
    # 정답으로 표시된 사진 수를 센다.
    correct_n <- sum(results$Result == "Correct")
    # 평가에 포함된 전체 사진 수이다.
    total_n <- nrow(results)
    # 정답 사진 수를 전체 사진 수로 나눈 뒤 100을 곱해 정확도(%)를 구한다.
    accuracy <- 100 * correct_n / total_n

    sprintf(
      "Team Test Accuracy (K=%d): %d/%d correct (%.1f%%)",
      input$K, correct_n, total_n, accuracy
    )
  })

  # 오답 사진을 먼저 놓고, 실제값과 예측값을 이미지 제목에 함께 표시한다.
  # 빨간 테두리는 오답, 초록 테두리는 정답을 뜻한다.
  output$our_gallery <- renderPlot({
    results <- team_results()
    # 오답(FALSE)을 먼저, 정답(TRUE)을 나중에 놓고 같은 결과 안에서는 파일명순으로 정렬한다.
    results <- results[order(results$Result == "Correct", results$Photo), ]
    n <- nrow(results)
    # 한 줄에 최대 네 개의 이미지를 배치한다.
    cols <- min(4, n)
    old <- par(
      mfrow = c(ceiling(n / cols), cols),
      mar = c(1, 1, 5, 1),
      cex.main = 1.25
    )
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))

    for (i in seq_len(n)) {
      # 평가표의 파일명에 해당하는 원본 사진 경로를 찾는다.
      photo_row <- match(results$Photo[i], our_info$file)
      # 정답에는 초록색, 오답에는 빨간색 테두리를 사용한다.
      border_colour <- if (results$Result[i] == "Correct") "darkgreen" else "firebrick3"
      image_title <- sprintf(
        "%s\n%s -> %s",
        results$Photo[i], results$Actual[i], results$Predicted[i]
      )

      plot_shoe(
        read_shoe(our_info$path[photo_row]),
        image_title
      )
      # 그림의 기존 테두리 위에 정오답 색상의 굵은 테두리를 덧그린다.
      box(col = border_colour, lwd = 4)
    }
  }, res = 105)

  # 선택 팀 사진의 예측과 정답 여부를 일반 텍스트로 표시한다.
  output$our_status <- renderText({
    b <- our_bundle()
    r <- b$result
    status <- if (is.na(r$correct)) {
      "Filename has no recognized category."
    } else if (r$correct) {
      "Correct prediction"
    } else {
      paste("Incorrect - actual:", b$info$category)
    }
    paste("Prediction:", r$prediction, "|", status)
  })

  # Shoe Search와 같은 순서로 팀 사진, 평균, 복원, Best match를 보여준다.
  output$our_match_plot <- renderPlot({
    b <- our_bundle()
    old <- par(mfrow = c(1, 4), mar = c(1, 1, 3, 1))
    # 이 출력 계산이 끝나면 이전 그래픽 설정을 복구해 다른 그림에 영향을 주지 않는다.
    on.exit(par(old))
    plot_shoe(b$x, "Our shoe")
    plot_shoe(catalog$mean, "Average shoe")
    plot_shoe(reconstruct(b$x, input$K), sprintf("Rebuilt (K=%d)", input$K))
    plot_shoe(
      read_shoe(b$result$top$path[1]),
      sprintf("Best: %04d (%s)", b$result$top$id[1], b$result$top$category[1])
    )
  }, res = 110)

  # 선택 팀 사진과 가까운 카탈로그 Top 5를 일반 Shiny 표로 표시한다.
  output$our_top5 <- renderTable({
    shown <- our_bundle()$result$top[, c("id", "category", "distance")]
    # 거리순으로 정렬된 Top 5에 1~5위 순위 열을 추가한다.
    shown <- cbind(Rank = 1:5, shown)
    # 표시용 거리만 소수 셋째 자리까지 반올림하며 검색 순서에는 영향을 주지 않는다.
    shown$distance <- round(shown$distance, 3)
    shown
  }, striped = TRUE, spacing = "xs", rownames = FALSE)

  # ---- Data 1: 오래 남는 곡과 멀리 퍼지는 곡 (data1_story.R) ----------------------
  data1_server(input, output, session)

  # ---- Data 2: 노래는 사람을 따라갈까, 말을 따라갈까? ---------------------------------
  # ① 보기: 사람 vs 노래 흐름 지도
  flow_out <- reactive({
    req(lang_ready, input$flow_country)
    pairs_d2[pairs_d2$source_market == input$flow_country, , drop = FALSE]
  })
  flow_people <- reactive({
    out <- flow_out()
    head(out[order(out$migration_flow_estimate, decreasing = TRUE), , drop = FALSE], input$flow_top_n)
  })
  flow_songs <- reactive({
    out <- flow_out()
    if (identical(input$flow_song_metric, "count")) return(head(out[order(out$chart_transition_tracks, decreasing = TRUE), , drop = FALSE], input$flow_top_n))
    out <- out[out$chart_transition_tracks >= MIN_RATIO_TRANSITIONS, , drop = FALSE]
    head(out[order(out$observed_expected_ratio, decreasing = TRUE), , drop = FALSE], input$flow_top_n)
  })
  output$flow_map_people <- renderPlotly(flow_map(
    flow_people(), "migration_flow_estimate", sprintf("사람: %s에서 많이 이주한 곳", ko(input$flow_country)),
    function(v) paste0(fmt_int(v), "명 (추정)")))
  output$flow_map_songs <- renderPlotly({
    if (identical(input$flow_song_metric, "count")) {
      flow_map(flow_songs(), "chart_transition_tracks", "노래: 이어진 곡 수가 많은 곳", function(v) paste0(fmt_int(v), "곡"))
    } else {
      flow_map(flow_songs(), "observed_expected_ratio", "노래: 나라 크기에 비해 많이 간 곳", vs_usual)
    }
  })
  output$flow_overlap_cards <- renderUI({
    pe <- flow_people(); so <- flow_songs()
    both <- sort(intersect(pe$target_market, so$target_market))
    card <- function(title, value, note = NULL) column(4, wellPanel(h5(title), h2(value), if (!is.null(note)) p(class = "text-muted", note)))
    tagList(
      fluidRow(
        card("두 지도에 모두 나온 나라", sprintf("%d곳 / %d곳", length(both), nrow(pe)), if (length(both)) paste(ko(both), collapse = ", ") else "없음"),
        card("사람이 많이 가는 곳 중 같은 말", sprintf("%d곳 / %d곳", sum(pe$shared_official_language), nrow(pe))),
        card("노래가 많이 가는 곳 중 같은 말", sprintf("%d곳 / %d곳", sum(so$shared_official_language), nrow(so)))),
      h4(sprintf("%s 사람이 많이 가는 %d곳 중 노래도 많이 가는 곳은 %d곳뿐입니다. 사람이 가는 곳은 %d곳이 같은 말을 쓰지만, 노래가 많이 가는 곳은 %d곳이 같은 말을 씁니다.",
                 ko(input$flow_country), nrow(pe), length(both), sum(pe$shared_official_language), sum(so$shared_official_language))))
  })
  output$flow_rank_compare <- renderPlotly({
    so <- flow_songs()
    count_mode <- identical(input$flow_song_metric, "count")
    right <- if (count_mode) paste0(fmt_int(so$chart_transition_tracks), "곡") else sprintf("보통보다 %.1f배 (%s곡)", so$observed_expected_ratio, fmt_int(so$chart_transition_tracks))
    rank_compare(flow_people(), so, right, if (count_mode) "노래가 많이 간 순서 (곡 수)" else "노래가 나라 크기에 비해 많이 간 순서", input$flow_country)
  })
  # 출발 나라가 바뀌면 도착 나라 목록을 이주량 순으로 다시 채우고, 노래 지도 1위를 기본으로 고른다.
  observeEvent(list(input$flow_country, input$flow_song_metric, input$flow_top_n), {
    out <- flow_out()
    targets <- out$target_market[order(out$migration_flow_estimate, decreasing = TRUE)]
    keep <- if (isTruthy(input$flow_target) && input$flow_target %in% targets) input$flow_target
            else if (nrow(flow_songs())) flow_songs()$target_market[1] else targets[1]
    updateSelectInput(session, "flow_target", choices = setNames(targets, ko(targets)), selected = keep)
  })
  output$origin_scatter <- renderPlotly({
    out <- flow_out()
    fig <- plot_ly(source = "origin_scatter")
    for (sh in 0:1) {
      s <- out[out$shared_official_language == sh, , drop = FALSE]
      if (!nrow(s)) next
      fig <- fig %>% add_trace(
        type = "scatter", mode = "markers+text", x = s$migration_flow_estimate + 1, y = s$observed_expected_ratio,
        text = ko(s$target_market), textposition = "top center", textfont = list(size = 9, color = "#666"), customdata = s$target_market,
        marker = list(size = 10, color = LANG_COLORS[sh + 1], opacity = 0.85, line = list(width = 0.5, color = "#333")), name = LANG_NAMES[sh + 1],
        hovertext = sprintf("%s → %s<br>이주한 사람 %s명 (추정)<br>이어진 노래 %s곡 (보통이라면 %s곡)<br>%s", ko(s$source_market), ko(s$target_market),
                            fmt_int(s$migration_flow_estimate), fmt_int(s$chart_transition_tracks), fmt_int(s$expected_transitions), vs_usual(s$observed_expected_ratio)),
        hoverinfo = "text")
    }
    fig %>% layout(title = sprintf("%s에서 가는 모든 나라 · 점을 누르면 오른쪽에 자세히", ko(input$flow_country)),
                   xaxis = list(title = "이주한 사람 (명, 눈금이 10배씩 커짐)", type = "log"), yaxis = list(title = "노래가 이어진 정도 (보통보다 몇 배)"),
                   shapes = list(dotted_hline(1)), annotations = hline_note("보통만큼 (1배)"),
                   legend = list(orientation = "h", y = 1.02, x = 0, yanchor = "bottom"), margin = list(t = 70)) %>%
      event_register("plotly_click")
  })
  observeEvent(event_data("plotly_click", source = "origin_scatter"), {
    e <- event_data("plotly_click", source = "origin_scatter")
    if (!is.null(e$customdata)) updateSelectInput(session, "flow_target", selected = e$customdata[[1]])
  })
  flow_route <- reactive({
    req(input$flow_target)
    fwd <- flow_out()[flow_out()$target_market == input$flow_target, , drop = FALSE]
    req(nrow(fwd) == 1)
    rev <- pairs_d2[pairs_d2$source_market == input$flow_target & pairs_d2$target_market == input$flow_country, , drop = FALSE]
    list(fwd = fwd, rev = rev)
  })
  output$flow_route_table <- renderTable({
    r <- flow_route()
    vals <- function(d) c(paste0(fmt_int(d$migration_flow_estimate), "명"), paste0(fmt_int(d$chart_transition_tracks), "곡"),
                          paste0(fmt_int(d$expected_transitions), "곡"), vs_usual(d$observed_expected_ratio))
    t <- data.frame(항목 = c("이주한 사람 (추정)", "이어진 노래", "보통이라면", "보통보다 몇 배", "같은 말?", "거리"),
                    a = c(vals(r$fwd), if (r$fwd$shared_official_language == 1) "같음" else "다름", paste0(fmt_int(r$fwd$distance_km), "km")),
                    b = c(vals(r$rev), "", ""), check.names = FALSE)
    names(t) <- c("", paste(ko(input$flow_country), "→", ko(input$flow_target)), paste("반대로", ko(input$flow_target), "→", ko(input$flow_country)))
    t
  }, striped = TRUE, spacing = "xs")
  output$flow_route_langs <- renderText({
    r <- flow_route()
    sprintf("%s 공식 언어: %s · %s 공식 언어: %s (언어 코드)", ko(input$flow_country), r$fwd$source_official_languages, ko(input$flow_target), r$fwd$target_official_languages)
  })

  # ② 의심하기: 체크박스 조합에 맞는 미리 계산된 결과(16개 조합)를 고른다.
  switch_flags <- reactive(c(isTRUE(input$ctrl_size), isTRUE(input$ctrl_distance), isTRUE(input$ctrl_region)))
  switch_current <- reactive({
    req(lang_ready)
    f <- switch_flags()
    switch_row(f[1], f[2], f[3], isTRUE(input$ctrl_language))
  })
  switch_other <- reactive({
    f <- switch_flags()
    switch_row(f[1], f[2], f[3], !isTRUE(input$ctrl_language))
  })
  output$switch_metrics <- renderUI({
    r <- switch_current(); o <- switch_other()
    now <- times(r$transitions_multiplier_for_10x_migration); alt <- times(o$transitions_multiplier_for_10x_migration)
    tagList(
      fluidRow(
        column(6, wellPanel(h5("이주한 사람이 10배 많은 나라쌍이면, 노래는"), h3(paste(now, "더 이어짐")),
                            p(class = "text-muted", paste("맞춘 조건:", sub("공용어", "같은 말", r$controls_label))))),
        column(6, wellPanel(h5("우연일까?"), h3(plain_chance(r$qap_two_sided_p)), p(class = "text-muted", "나라 이름을 999번 뒤섞어 비교한 결과")))
      ),
      if (isTRUE(input$ctrl_language)) p(HTML(sprintf(
        "같은 말까지 맞추니 <b>%s → %s</b>로 줄었습니다. 줄어든 만큼이 '같은 말' 덕분이었고, 남은 만큼이 사람이 오가는 것과 함께 움직이는 몫입니다.", alt, now)))
      else p(HTML(sprintf("스위치를 켜 보세요. 같은 말까지 맞추면 <b>%s → %s</b>로 바뀝니다.", now, alt)))
    )
  })
  output$switch_scatter <- renderPlotly({
    r <- switch_current()
    adjusted_scatter(L$points[L$points$combo_id == r$combo_id, , drop = FALSE], r$slope_log_log, point_ranges,
                     "점 하나 = 나라쌍 하나 · 선이 가파를수록 사람 따라 노래도 감")
  })
  output$switch_ladder <- renderPlotly(ladder_chart(switch_current()$combo_id))

  # ③ 발견
  output$lang_line <- renderPlotly({
    req(lang_ready, input$lang_band)
    language_line_chart(input$lang_band)
  })

  # ④ 확인: 사람 vs 노래 히트맵 (칸 클릭 → 나라쌍 목록)
  heat_cell <- reactiveVal(NULL)
  heat_data <- reactive({
    req(lang_ready, input$heat_grouping)
    L$heat[L$heat$grouping == input$heat_grouping & L$heat$shared_language_pairs_excluded == isTRUE(input$heat_exclude), , drop = FALSE]
  })
  output$heat_people <- renderPlotly(heat_figure(heat_data(), "people", heat_order(input$heat_grouping), "사람 (이주)", "heat_people"))
  output$heat_songs <- renderPlotly(heat_figure(heat_data(), "songs", heat_order(input$heat_grouping), "노래 (차트)", "heat_songs"))
  for (src in c("heat_people", "heat_songs")) local({
    s <- src
    observeEvent(event_data("plotly_click", source = s), {
      e <- event_data("plotly_click", source = s)
      if (is.null(e$customdata)) return()
      parts <- strsplit(e$customdata[[1]], "|", fixed = TRUE)[[1]]
      heat_cell(list(grouping = input$heat_grouping, source = parts[1], target = parts[2]))
    })
  })
  output$heat_cell_ui <- renderUI({
    cell <- heat_cell()
    if (is.null(cell) || cell$grouping != input$heat_grouping) return(p(class = "text-muted", "칸을 누르면 그 칸에 들어 있는 나라쌍 목록이 나옵니다."))
    cols <- if (cell$grouping == "un_region") c("source_region", "target_region") else c("source_language_bloc", "target_language_bloc")
    d <- pairs_d2[pairs_d2[[cols[1]]] == cell$source & pairs_d2[[cols[2]]] == cell$target, , drop = FALSE]
    if (isTRUE(input$heat_exclude)) d <- d[d$shared_official_language == 0, , drop = FALSE]
    tagList(h4(sprintf("고른 칸: %s → %s · 나라쌍 %d개 (이어진 노래가 많은 순)", region_ko(cell$source), region_ko(cell$target), nrow(d))),
            renderTable(route_table(head(d[order(d$chart_transition_tracks, decreasing = TRUE), , drop = FALSE], 15)), striped = TRUE, spacing = "xs"))
  })

  # ⑤ 비교: 차트 겹침
  sim_outcome <- reactive(if (identical(input$similarity_measure, "ex")) "mean_monthly_jaccard_ex_global" else "mean_monthly_jaccard")
  output$sim_medians <- renderPlotly({
    req(lang_ready)
    m <- L$sim_medians
    names_of <- c("shared_official_language 0" = "다른 말", "shared_official_language 1" = "같은 말",
                  "same_un_region 0" = "다른 대륙", "same_un_region 1" = "같은 대륙")
    lab <- unname(names_of[paste(m$grouping, m$value)])
    v <- 100 * m[[sim_outcome()]]
    counts <- mapply(function(g, val) median(chart_similarity$mean_shared_tracks[as.integer(chart_similarity[[g]]) == val]), m$grouping, m$value)
    txt <- if (sim_outcome() == "mean_monthly_jaccard") sprintf("%.0f%%<br>한 달 약 %.0f곡", v, counts) else sprintf("%.0f%%", v)
    plot_ly(x = factor(lab, levels = unname(names_of)), y = v, type = "bar", marker = list(color = ifelse(m$value == 1, "#D9822B", "#5B7DB1")),
            text = txt, textposition = "outside", hoverinfo = "text") %>%
      layout(title = "두 나라 차트에서 겹치는 곡 (보통 값)", yaxis = list(title = "겹치는 곡 비율 (%)", range = c(0, 50)), xaxis = list(title = ""), margin = list(t = 50))
  })
  output$sim_ladder <- renderPlotly({
    req(lang_ready)
    lad <- L$sim_ladder[L$sim_ladder$outcome == sim_outcome() & L$sim_ladder$step <= 3, ]
    lad <- lad[order(lad$step), ]
    labels <- c("아무것도 안 맞춤", "+ 거리", "+ 대륙", "+ 같은 말")
    found <- lad$qap_two_sided_p < 0.05 & lad$partial_r > 0
    plot_ly(y = factor(labels, levels = rev(labels)), x = rep(1, nrow(lad)), type = "bar", orientation = "h",
            marker = list(color = ifelse(found, "#2B7A9B", "#D5D9DE")),
            text = ifelse(found, "관계 있음", "관계 없음 (우연 수준)"), textposition = "inside", insidetextanchor = "middle",
            textfont = list(color = ifelse(found, "white", "#444"), size = 14), hoverinfo = "none") %>%
      layout(title = "사람이 많이 오가면 차트도 더 겹칠까? 조건을 하나씩 맞추면", xaxis = list(visible = FALSE, range = c(0, 1)),
             yaxis = list(title = "", automargin = TRUE), margin = list(t = 50), bargap = 0.25)
  })
  sim_top <- reactive({
    req(lang_ready, input$chart_similarity_country, input$similarity_top_n)
    f <- input$chart_similarity_country
    t <- chart_similarity[chart_similarity$country_a == f | chart_similarity$country_b == f, , drop = FALSE]
    t$other_country <- ifelse(t$country_a == f, t$country_b, t$country_a)
    t$similarity <- t[[sim_outcome()]]
    head(t[order(t$similarity, decreasing = TRUE), , drop = FALSE], input$similarity_top_n)
  })
  output$sim_map <- renderPlotly({
    t <- sim_top()
    f <- input$chart_similarity_country
    sim_max <- max(chart_similarity[[sim_outcome()]])
    first <- t$country_a == f
    fig <- plot_ly()
    legend_done <- c(FALSE, FALSE)
    for (i in seq_len(nrow(t))) {
      k <- t$shared_official_language[i] + 1
      lon <- if (first[i]) c(t$longitude_a[i], t$longitude_b[i]) else c(t$longitude_b[i], t$longitude_a[i])
      lat <- if (first[i]) c(t$latitude_a[i], t$latitude_b[i]) else c(t$latitude_b[i], t$latitude_a[i])
      fig <- fig %>% add_trace(inherit = FALSE, type = "scattergeo", mode = "lines", lon = lon, lat = lat, opacity = 0.7,
                               line = list(width = 1 + 8 * t$similarity[i] / sim_max, color = LANG_COLORS[k]),
                               text = sprintf("%s ↔ %s<br>겹치는 비율 %.0f%% (한 달 평균 %.0f곡)<br>%s", ko(f), ko(t$other_country[i]), 100 * t$similarity[i], t$mean_shared_tracks[i], LANG_NAMES[k]),
                               hoverinfo = "text", name = LANG_NAMES[k], showlegend = !legend_done[k])
      legend_done[k] <- TRUE
    }
    fig %>%
      add_trace(inherit = FALSE, type = "scattergeo", mode = "markers+text", lon = I(ifelse(first, t$longitude_b, t$longitude_a)),
                lat = I(ifelse(first, t$latitude_b, t$latitude_a)), text = I(ko(t$other_country)), textposition = "top center",
                marker = list(size = 7, color = "#444"), hoverinfo = "skip", showlegend = FALSE) %>%
      layout(title = sprintf("%s와 차트에 같은 곡이 많이 오르는 나라 (선 굵기 = 겹치는 비율)", ko(f)), geo = GEO_LAYOUT,
             margin = list(l = 0, r = 0, t = 45, b = 0), legend = list(orientation = "h", y = -0.02, x = 0))
  })
  output$sim_table <- renderTable({
    t <- sim_top()
    mine <- ifelse(t$country_a == input$chart_similarity_country, t$mean_tracks_a, t$mean_tracks_b)
    theirs <- ifelse(t$country_a == input$chart_similarity_country, t$mean_tracks_b, t$mean_tracks_a)
    out <- data.frame(나라 = ko(t$other_country), `겹치는 비율` = sprintf("%.0f%%", 100 * t$similarity),
               `한 달 평균 겹친 곡` = sprintf("%.0f곡", t$mean_shared_tracks), 차트곡 = sprintf("%.0f / %.0f", mine, theirs),
               `같은 말?` = ifelse(t$shared_official_language == 1, "같음", "다름"), `같은 대륙?` = ifelse(as.logical(t$same_un_region), "같음", "다름"),
               `거리 (km)` = fmt_int(t$geographic_distance_km), `서로 이주한 사람 (추정, 명)` = fmt_int(t$bilateral_migration_flow), check.names = FALSE)
    names(out)[names(out) == "차트곡"] <- paste(ko(input$chart_similarity_country), "차트 곡 / 상대 차트 곡")
    out
  }, striped = TRUE, spacing = "xs")
  output$sim_excluded <- renderText({
    req(lang_ready, !is.null(similarity_coverage))
    ex <- similarity_coverage$country[!as.logical(similarity_coverage$included_in_pair_analysis)]
    sprintf("차트가 있던 기간이 6년 중 80%%가 안 되는 %d개 나라는 ⑤에서만 빠집니다(예: 한국은 Spotify가 2021년 2월에 들어옴): %s",
            length(ex), paste(ko(ex), collapse = ", "))
  })

  # 더 확인한 것
  output$stream_bars <- renderPlotly({
    req(lang_ready)
    groups <- c("낮음", "중간", "높음"); names_of <- c("작은 곡", "중간 곡", "큰 히트곡")
    fig <- plot_ly()
    for (spec in list(c("기존 통제", "#C9CED6", "나라 크기·거리·대륙 맞춤"), c("기존 통제 + 공용어", "#D9822B", "+ 같은 말까지 맞춤"))) {
      s <- L$stream[L$stream$controls_label == spec[1], ]
      s <- s[match(groups, s$stream_group), ]
      fig <- fig %>% add_trace(type = "bar", x = factor(names_of, levels = names_of), y = s$transitions_multiplier_for_10x_migration - 1, base = 1,
                               name = spec[3], marker = list(color = spec[2]),
                               text = times(s$transitions_multiplier_for_10x_migration), textposition = "outside", hoverinfo = "text")
    }
    fig %>% layout(barmode = "group", title = "이주 10배일 때 노래는 몇 배? (곡 크기별)", yaxis = list(title = "몇 배", range = c(1, 1.7)),
                   xaxis = list(title = ""), margin = list(t = 50), legend = list(orientation = "h", y = 1.02, x = 0, yanchor = "bottom"))
  })
  output$stream_note <- renderText({
    req(lang_ready)
    s <- L$stream[L$stream$controls_label == "기존 통제", ]
    tot <- setNames(s$total_transitions, s$stream_group)
    sprintf("%s 이어진 곡 수: 작은 곡 %s · 중간 곡 %s · 큰 히트곡 %s.", TXT_STREAM, fmt_int(tot["낮음"]), fmt_int(tot["중간"]), fmt_int(tot["높음"]))
  })
  output$robust_table <- renderTable({
    req(lang_ready)
    r <- L$robustness
    data.frame(`어떤 나라로 계산했나` = ifelse(startsWith(r$sample, "70"), "70개 나라 전부", "처음부터 차트가 있던 55개 나라 (첫날 몰린 기록 뺌)"),
               `맞춘 조건` = sub("공용어", "같은 말", sub("기존 통제", "나라 크기·거리·대륙", r$controls_label)),
               `이주 10배 → 노래` = times(r$transitions_multiplier_for_10x_migration), `우연일까?` = plain_chance(r$qap_two_sided_p), check.names = FALSE)
  }, striped = TRUE, spacing = "xs")

  # 통계를 아는 사람용
  output$stats_switch_table <- renderTable({
    req(lang_ready)
    d <- L$switch[match(LADDER_COMBOS, L$switch$combo_id), ]
    data.frame(`맞춘 조건` = d$controls_label, `부분 r` = fmt_r(d$partial_r), `기울기 b` = sprintf("%.3f", d$slope_log_log),
               `이주 10배 → 노래` = times(d$transitions_multiplier_for_10x_migration), `QAP p` = fmt_p(d$qap_two_sided_p), check.names = FALSE)
  }, striped = TRUE, spacing = "xs")
  output$stats_sim_table <- renderTable({
    req(lang_ready)
    s <- L$sim_ladder
    data.frame(`차트 겹침` = ifelse(s$outcome == "mean_monthly_jaccard", "공통곡 포함", "공통곡 제외"), `맞춘 조건` = s$step_label,
               `부분 r` = fmt_r(s$partial_r), `QAP p` = fmt_p(s$qap_two_sided_p), check.names = FALSE)
  }, striped = TRUE, spacing = "xs")
  output$annual_table <- renderTable({
    req(lang_ready)
    a <- L$annual
    data.frame(연도 = as.character(a$year), `차트가 있던 나라` = a$markets_with_chart_by_jan1,
               `단순 상관 (70개 전부)` = fmt_r(a$spearman_all70_including_inactive),
               `단순 상관 (차트가 있던 나라만)` = fmt_r(a$spearman_active_markets_only),
               `부분 r (55개)` = fmt_r(a$partial_r_55_clean),
               `부분 r (55개, +공용어)` = fmt_r(a$partial_r_55_clean_with_language), check.names = FALSE)
  }, striped = TRUE, spacing = "xs")

  # ---- AI 탭의 정적 표 ------------------------------------------------------
  # 팀이 실제로 수행한 AI 활용과 검토 내용을 표로 표시한다.
  output$ai_table <- renderTable(data.frame(
    Tab = c("Shoe Search", "Explain PCA", "Our Shoes", "Data 1 · Stay or Spread", "Data 2 · Migration & Language"),
    `What AI did` = c(
      "AI generated the code for image preprocessing, PCA-based similarity search, Top 5 matching, and category prediction.",
      "AI generated the code for the required PCA visualizations in Steps 1–6 and the additional cumulative explained variance graph.",
      "AI generated the code for image preprocessing, PCA-based similarity search, Top 5 matching, category prediction, and team test accuracy visualization.",
      "AI reorganised the saved Data 1 results around three research questions (first-week stay and later spread, adjusted and early-spread-excluded comparisons, prediction scores), added supporting views (an audio PCA map) and wrote the bundling scripts.",
      "AI implemented the side-by-side people/song flow maps, the control-switch partial-regression plot whose regression line changes with the selected controls, the migration × official-language line chart, clickable people-vs-song heatmaps by region and language bloc, the stream-group comparison and the chart-similarity control ladder."
    ),
    `What we did` = c(
      "We unpacked the end-to-end PCA code using the concepts learned in class and verified each stage. To make the prediction process easier to understand, we added Top 5 images, category-vote and tie-break explanations, reorganized the results, and compared K values using our team photos before choosing K=42 as the default.",
      "We followed the instructor’s requirements for Steps 1–6. After discussing visualization options with our teammates, we chose to add a cumulative explained variance graph to help users understand how much variation is retained as K increases.",
      "We collected 12 real shoe photos and tested K values from 1 to 100. Although K=42 achieved the highest category classification accuracy (83.3%), we discovered that some Best Matches looked visually different from the input shoes. Through this observation, we identified a limitation of the model, as classification accuracy alone does not fully reflect visual similarity.",
      "We chose the question of how songs appear across country charts and reviewed first-entry dates and simultaneous arrivals as the event definition.",
      "We questioned the first result, checked whether the yearly rise was caused by markets without charts, added shared official language as a control, chose controlled figures, and interpreted QAP as an association, not a causal effect."
    ), check.names = FALSE
  ))
  # 팀원별 AI 사용 성찰을 표로 표시한다.
  output$ai_reflection <- renderTable(data.frame(
    Member = team_members,
    # 각 팀원 이름에 맞는 성찰 내용을 선택한다.
    Reflection = ifelse(
      team_members == "Juwon Lee",
      paste(
        "AI was helpful at the beginning because it produced a working version of the Shoe Search code and connected preprocessing, PCA, distance calculation, and prediction all at once. However, because many steps were written together, I did not fully understand the role of each part at first. I went through the code again using what I had learned in class and checked how each step affected the output. We also felt that a table of IDs and distances was not enough to understand the result, so I added the Top 5 images and category votes. This made it easier to see why the model produced a particular prediction.",
        "One part I questioned was the explanation of K. AI initially made it sound as though using more principal components would generally improve performance, with increased computation being the main disadvantage. This did not match my understanding of PCA, since PCA preserves overall variation but does not directly try to separate categories. When we compared different K values using our team photos, the accuracy did not continuously improve as K increased. This helped me understand that explained variance, reconstruction quality, and classification accuracy are different. We chose K=42 because it performed best on our 12 photos, although I understand that this is only a provisional choice based on a small dataset. I learned that AI can provide a useful starting point, but I still need to question its explanations and check them against both course concepts and actual results.",
        sep = "\n\n"
      ),
      ifelse(
        team_members == "Moona Cho",
        paste(
          "AI helped me follow the PCA code and explain the Explain PCA tab. However, at K = 42, Explain PCA Step 7 showed 83.44%, while Our Shoes showed 83.3%, which initially made me question whether there was a calculation error. After reviewing the code, I understood that the first value measured the proportion of total variation retained across the catalogue images, while the second measured prediction accuracy on our team’s photos.",
          "This experience helped me understand that PCA preserves differences between images, but those differences do not necessarily help distinguish shoe categories. Since variation in background or lighting can also be retained, I learned to interpret explained variance and prediction accuracy separately. I also realized the importance of checking AI explanations against the code and course concepts, rather than relying on them alone, so that I can explain the results in my own words.",
          sep = "\n\n"
        ),
        ifelse(
          team_members == "Jiwon Hyung",
          paste(
            "AI helped me turn my ideas into working graphs quickly, but I still had to review how the results were presented. In the country reach comparison chart, the largest proportion was about 26 percent while the vertical axis extended to 100 percent, so I adjusted the scale to make the differences clearer. AI also added several checks and conditions when a simple install.packages() call would have been enough for our setup. I went through these steps and removed unnecessary code, which taught me that more complicated code is not always better. While preparing the shoe photos, I also noticed that their orientation could affect predictions, although I could not align every photo consistently.",
            "Working on Data 1 helped me understand why the mean and median should be considered together. Average country reach increased across duration groups, but the median remained one country in every group, showing that a higher average does not necessarily describe the typical song. I also learned that what we display in a chart can differ from what we include in the calculation. We hid songs reaching only one country in the comparison chart but kept them in the denominator so the bars still represented shares of all songs in each group. Through this experience, I learned that AI can make implementation faster, but clear presentation and accurate interpretation still depend on my own judgment.",
            sep = "\n\n"
          ),
          ifelse(
            team_members == "Seungyeon Yoo",
          paste(
            "AI was helpful in developing our R Shiny application, especially for writing code for image preprocessing, shoe search using PCA, and data visualization. However, some of the code generated by AI had errors, so we had to fix them through testing and debugging. I also worked on resolving file path and package compatibility issues. For Data 1, we came up with our own research question, decided how to group the Spotify data, and chose graphs and statistics to make the comparisons clear and meaningful.",
            "Through this project, I learned that getting the code to run successfully does not necessarily mean the model performs well. We tested different K values from 1 to 100 using 12 shoe photos and found that K=42 correctly classified 10 of them. This showed me that classification accuracy alone cannot fully capture visual similarity. Working on Data 1 also taught me that choosing the right visualizations and interpreting the results are just as important as writing code. In the end, I learned the importance of solving problems independently, checking results from AI, and making my own analytical decisions rather than simply trusting the output.",
            sep = "\n\n"
          ),
            ifelse(
              team_members == "Kamelia Daddi",
              "Due to illness, I was unable to participate in this assignment.",
              ""
            )
          )
        )
      )
    ),
    # 공백이나 문장부호가 있는 표의 열 이름을 R이 임의로 바꾸지 않게 한다.
    check.names = FALSE
  ))
}

# 위에서 정의한 화면(ui)과 계산 로직(server)을 결합해 Shiny 앱 객체를 만든다.
shinyApp(ui, server)
  
