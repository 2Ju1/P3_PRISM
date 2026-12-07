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
    explained = fit$sdev^2 / total_var, metadata = metadata,
    # 전처리한 카탈로그 픽셀(0~255)을 raw로 보관한다: 2,000 x 4,096 바이트 = 8MB.
    # Top 5 사진을 그릴 때 PNG 파일을 다시 읽지 않기 위해 쓴다.
    pixels = matrix(as.raw(X), nrow = nrow(X))
  )
  # 계산한 결과 목록을 함수의 반환값으로 돌려준다.
  ans
}

# ---- 2-1. PCA 모델 캐시 (속도 개선) -------------------------------------------
# 2,000장을 읽고 PCA를 계산하는 데 약 15초가 걸린다. 한 번 만든 모델을 cache/에 저장하고
# 다음 실행부터는 읽기만 한다. 카탈로그 사진, metadata, 설정이 바뀌면 지문(fingerprint)이
# 달라지므로 자동으로 다시 만든다. 결과(PC, 점수, Top 5)는 매번 새로 계산한 것과 같다.
# read_shoe()나 모델 내용을 바꾸면 ENGINE_VERSION을 올려 기존 캐시를 무효로 만든다.
ENGINE_VERSION <- "pca-engine-1"
model_cache_path <- file.path("cache", "pca_model.rds")
loo_cache_path <- file.path("cache", "catalog_loo_accuracy.rds")

# 파일 날짜는 git clone/배포 때 바뀌므로 내용(MD5)으로 비교한다.
catalog_fingerprint <- function() {
  list(engine = ENGINE_VERSION, image_size = image_size, max_pcs = max_pcs, seed = 39209L,
       metadata_md5 = unname(tools::md5sum(metadata_path)), image_md5 = unname(tools::md5sum(catalog_paths)))
}

load_or_build_model <- function() {
  fp <- catalog_fingerprint()
  if (file.exists(model_cache_path)) {
    cached <- tryCatch(readRDS(model_cache_path), error = function(e) NULL)
    if (!is.null(cached) && identical(cached$fingerprint, fp)) return(cached)
    message("PCA cache is outdated: rebuilding it.")
  }
  model <- build_model()
  model$fingerprint <- fp
  # 쓰기 권한이 없는 서버에서도 앱이 멈추지 않도록 저장 실패는 경고만 남긴다.
  tryCatch({
    dir.create(dirname(model_cache_path), showWarnings = FALSE, recursive = TRUE)
    saveRDS(model, model_cache_path)
  }, error = function(e) warning("Could not save the PCA cache: ", conditionMessage(e), call. = FALSE))
  model
}

catalog <- load_or_build_model()

# 카탈로그 사진 row번의 전처리 픽셀(길이 4,096). 파일을 다시 읽지 않는다.
catalogue_pixels <- function(row) as.numeric(as.integer(catalog$pixels[row, ]))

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

# ---- 3-1. 모든 K의 거리를 한 번에 계산 (속도 개선) --------------------------
# 사진 하나의 100개 PCA 점수를 한 번만 구한 뒤, 2,000장과의 제곱 거리를 K=1~100 전부에 대해
# 누적합으로 만든다: d2_K(i) = d2_(K-1)(i) + (s_iK - z_K)^2
# 그러면 K 슬라이더를 움직일 때는 계산 없이 이 표의 K번째 열만 꺼내 쓰면 된다.
# 제곱근은 순서를 바꾸지 않으므로 순위는 제곱 거리로 정하고, 화면에 보일 5개만 제곱근을 구한다.
photo_cum <- function(x, exclude_row = NA_integer_) {
  z <- query_scores(x, max_pcs)
  S <- catalog$scores
  # rep(z, each = 행 수)로 z를 각 열에 맞춰 늘려 한 번의 행렬 연산으로 뺀다.
  diff2 <- (S - rep(z, each = nrow(S)))^2
  # 열 방향 누적합: K번째 열 = 1~K번째 PC 제곱 차이의 합
  for (j in 2:ncol(diff2)) diff2[, j] <- diff2[, j - 1L] + diff2[, j]
  # 카탈로그 사진은 자기 자신과의 거리가 0이므로 결과에서 뺀다.
  if (!is.na(exclude_row)) diff2[exclude_row, ] <- Inf
  list(z = z, cum = diff2)
}

# Top 5에서 가장 많이 나온 카테고리. 2-2-1 동률이면 동률 중 가장 가까운 사진의 카테고리.
vote_top5 <- function(top_categories) {
  counts <- table(factor(top_categories, levels = categories))
  tied <- names(counts)[counts == max(counts)]
  list(votes = counts, prediction = top_categories[which(top_categories %in% tied)[1]])
}

# photo_cum() 결과에서 K번째 열만 써서 Top 5, 득표, 예측, 정답 여부를 만든다.
match_at_k <- function(pc, k, true_label = NA_character_) {
  d2 <- pc$cum[, k]
  rows <- order(d2)[1:5]
  top <- catalog$metadata[rows, c("id", "category"), drop = FALSE]
  top$distance <- sqrt(d2[rows])
  top$path <- catalog_paths[rows]
  top$row <- rows
  vote <- vote_top5(top$category)
  correct <- if (length(true_label) == 0 || is.na(true_label) || !nzchar(true_label)) NA else identical(vote$prediction, true_label)
  list(top = top, votes = vote$votes, prediction = vote$prediction, correct = correct, score = pc$z[seq_len(k)])
}

# 예전 함수와 같은 결과를 돌려주는 호환용 함수 (사진 하나, K 하나)
find_matches <- function(x, k, exclude_id = NA_integer_, true_label = NA_character_) {
  match_at_k(photo_cum(x, match(exclude_id, catalog$metadata$id)), k, true_label)
}

# K=1~100 전부의 예측을 한 번에 만든다 (팀 사진처럼 고정된 사진용).
predict_all_k <- function(pc) {
  vapply(seq_len(max_pcs), function(k) vote_top5(catalog$metadata$category[order(pc$cum[, k])[1:5]])$prediction, "")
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

# ---- 4-1. 팀 사진 미리 계산 (속도 개선) -------------------------------------
# 예전에는 Our Shoes 탭에서 K를 바꿀 때마다 팀 사진을 모두 다시 읽고 검색했다.
# 이제 앱이 시작될 때 사진마다 한 번만 읽고, 모든 K의 거리와 예측을 저장해 둔다.
team_set <- lapply(seq_len(nrow(our_info)), function(i) {
  x <- read_shoe(our_info$path[i])
  pc <- photo_cum(x)
  list(x = x, pc = pc, prediction = predict_all_k(pc))
})
names(team_set) <- our_info$file
# 라벨이 있는 팀 사진의 K별 정확도도 모든 세션에서 같으므로 한 번만 계산한다.
team_labelled <- which(!is.na(our_info$category))
team_accuracy_df <- if (length(team_labelled)) {
  correct <- vapply(team_labelled, function(i) team_set[[i]]$prediction == our_info$category[i], logical(max_pcs))
  correct_n <- rowSums(matrix(correct, nrow = max_pcs))
  data.frame(K = seq_len(max_pcs), Correct = as.integer(correct_n), Total = length(team_labelled), Accuracy = correct_n / length(team_labelled))
} else NULL

# 카탈로그 2,000장으로 본 K별 정확도 (한 장씩 빼고 나머지 1,999장으로 맞히기).
# 계산이 오래 걸려 build/build_pca_cache.R로 미리 만들어 두고, 앱은 읽기만 한다.
catalog_loo <- if (file.exists(loo_cache_path)) {
  cached <- tryCatch(readRDS(loo_cache_path), error = function(e) NULL)
  if (!is.null(cached) && identical(cached$fingerprint, catalog$fingerprint)) cached$accuracy else NULL
} else NULL

# Spotify chart diffusion and international mobility files are derived in advance.
# The 10 GB source chart is never loaded by the app.

# ---- Data 2 공통 문구: Streamlit(app.py)의 같은 이름 상수와 문장을 맞춘다 ---------------
# 화면 문구는 통계 용어 없이 쓴다. 전문 수치는 맨 아래 "통계를 아는 사람용" 접기에만 둔다.
TXT_SAMPLE <- "자료: Spotify 나라별 일간 차트 2017–2022 · 70개 나라 · 이주민 수는 나라쌍별 추정치"
TXT_SIMILARITY_SAMPLE <- "56개 나라 · 나라쌍 1,540개"
TXT_CAUSAL <- "함께 움직이는 경향일 뿐, 이주민이 곡을 퍼뜨렸다는 증거는 아닙니다."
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
LANG_NAMES <- c("공용어 다름", "공용어 같음")
MIN_RATIO_TRANSITIONS <- 10
REGION_KO <- c(Africa = "아프리카", Americas = "아메리카", Asia = "아시아", Europe = "유럽", Oceania = "오세아니아")
LADDER_COMBOS <- c(0, 8, 12, 14, 15)     # 아무것도 안 맞춤 → 나라 크기 → +거리 → +대륙 → +같은 말
LADDER_LABELS <- c("아무것도 안 맞춤", "나라 크기 맞춤", "+ 거리", "+ 대륙", "+ 공용어")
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
PEOPLE_COLOR <- "#9AA3AD"   # 이주민
SONG_COLOR <- "#2B7A9B"     # 곡
D2_SONG_MIN_EXPECTED <- 20  # 예상 곡 수가 이보다 적은 길은 '몇 배'가 크게 출렁여서 곡 길 순위에서 뺀다

# 두 나라 사이 길: A→B와 B→A를 합친다. 몇 배 = 실제 합 / 예상 합 (결과 파일 값을 더하기만 한다).
d2_prepare_links <- function(p) {
  p$a <- pmin(p$source_market, p$target_market); p$b <- pmax(p$source_market, p$target_market)
  u <- aggregate(cbind(obs = chart_transition_tracks, exp = expected_transitions, mig = migration_flow_estimate, mexp = expected_migration) ~ a + b,
                 data = p, FUN = sum)
  first <- p[!duplicated(paste(p$a, p$b)), c("a", "b", "shared_official_language", "same_un_region", "distance_km")]
  u <- merge(u, first, by = c("a", "b"))
  u$song <- u$obs / u$exp; u$people <- u$mig / u$mexp
  u$key <- paste(u$a, u$b)
  u
}
d2_top_links <- function(u, layer, n) {
  if (layer == "songs") u <- u[u$exp >= D2_SONG_MIN_EXPECTED, , drop = FALSE]
  v <- if (layer == "songs") u$song else u$people
  head(u[order(v, decreasing = TRUE), , drop = FALSE], n)
}
pct <- function(x) sprintf("%.0f%%", 100 * mean(x))
D2_FOCUS_N <- 6  # 나라를 고르면 그 나라의 강한 길만 이만큼 보여 준다
d2_focus_links <- function(u, layer, focus) d2_top_links(u[u$a == focus | u$b == focus, , drop = FALSE], layer, D2_FOCUS_N)

# 세계 지도 위 네트워크. 점 = 나라, 선 = 강한 길. 색 = 공용어 같음/다름. 나라를 고르면 그 나라 길만 진하게.
d2_network <- function(u, layer, n, focus) {
  people <- d2_top_links(u, "people", n); songs <- d2_top_links(u, "songs", n)
  if (nzchar(focus)) { people <- d2_focus_links(u, "people", focus); songs <- d2_focus_links(u, "songs", focus) }
  edges <- switch(layer, people = people, songs = songs, both = people[people$key %in% songs$key, , drop = FALSE])
  faint <- if (layer == "both") rbind(people, songs)[!rbind(people, songs)$key %in% edges$key, , drop = FALSE] else edges[0, ]
  faint <- faint[!duplicated(faint$key), , drop = FALSE]
  fig <- plot_ly(source = "net_map")
  for (i in seq_len(nrow(faint))) {
    fig <- add_geo_route(fig, faint$a[i], faint$b[i], "#C9CED6", 1, 0.35, sprintf("%s – %s", ko(faint$a[i]), ko(faint$b[i])))
  }
  vmax <- max(if (layer == "songs") edges$song else edges$people, 1)
  for (i in seq_len(nrow(edges))) {
    e <- edges[i, ]
    k <- e$shared_official_language + 1
    on <- TRUE
    v <- if (layer == "songs") e$song else e$people
    w <- if (layer == "both") 4 else 1.2 + 5 * sqrt(v / vmax)
    hover <- sprintf("%s – %s<br>이주민: 예상의 %.1f배 (%s명)<br>곡: 예상의 %.1f배 (%s곡, 예상 %s곡)<br>%s",
                     ko(e$a), ko(e$b), e$people, fmt_int(e$mig), e$song, fmt_int(e$obs), fmt_int(e$exp), LANG_NAMES[k])
    fig <- add_geo_route(fig, e$a, e$b, LANG_COLORS[k], w, if (on) 0.8 else 0.08, hover)
  }
  # 범례는 늘 같은 순서로: 선 색만 설명하는 빈 선 두 개
  for (k in 2:1) fig <- fig %>% add_trace(inherit = FALSE, type = "scattergeo", mode = "lines", lon = c(NA, NA), lat = c(NA, NA),
                                          line = list(width = 4, color = LANG_COLORS[k]), name = LANG_NAMES[k], hoverinfo = "skip")
  nodes <- sort(unique(c(u$a, u$b)))
  deg <- table(factor(c(edges$a, edges$b), levels = nodes))
  fig %>%
    add_trace(inherit = FALSE, type = "scattergeo", mode = "markers", locations = I(unname(iso3_of[nodes])), locationmode = "ISO-3",
              customdata = nodes, text = sprintf("%s · 이 그림의 길 %d개", ko(nodes), as.integer(deg)), hoverinfo = "text",
              marker = list(size = ifelse(nodes == focus, 15, 5 + 1.5 * sqrt(as.integer(deg))), color = ifelse(nodes == focus, "#111", "#555"),
                            symbol = ifelse(nodes == focus, "star", "circle"), line = list(width = 1, color = "white")),
              showlegend = FALSE) %>%
    layout(geo = modifyList(GEO_LAYOUT, list(lataxis = list(range = c(-56, 78)))), margin = list(l = 0, r = 0, t = 10, b = 0),
           legend = list(orientation = "h", y = -0.02, x = 0)) %>%
    event_register("plotly_click")
}

# ---- 곡 하나 따라가기 (data2/song_journeys.csv, build/build_data2_journeys.py로 만듦) ----------
journeys_path <- file.path("data2", "song_journeys.csv")
JOURNEYS <- if (file.exists(journeys_path)) read.csv(journeys_path, stringsAsFactors = FALSE, encoding = "UTF-8") else NULL
JOURNEY_HOOK <- "No se habla de Bruno"
JOURNEY_END <- "Jugaste y Sufrí"
LANG_KO <- c(es = "스페인어", pt = "포르투갈어", en = "영어")
RING_MIGRANT <- "#6B7480"
journey_more <- if (!is.null(JOURNEYS)) unique(JOURNEYS$title[JOURNEYS$role == "more"]) else character(0)
journey_choices <- c(setNames(JOURNEY_HOOK, paste0(JOURNEY_HOOK, " (콜롬비아)")),
                     setNames(journey_more, sprintf("%s (%s)", journey_more, ko(JOURNEYS$country[match(journey_more, JOURNEYS$title)]))))

# 곡이 시작한 날 차트가 있던 나라 중에서 두 무리를 고른다.
#  이주민 무리: 출발 나라와 이주민이 가장 많이 오간 나라 5곳 (두 방향 합)
#  언어 무리: 곡 언어를 공용어로 쓰는 나라 (직접 확인한 두 곡 말고는 출발 나라의 공용어)
journey_groups <- function(title) {
  j <- JOURNEYS[JOURNEYS$title == title, ]
  origin <- j$country[j$day == 0][1]
  live <- L$lookup$market[as.Date(L$lookup$chart_start_date) < as.Date(j$date[j$day == 0][1])]
  both <- pairs_d2[(pairs_d2$source_market == origin | pairs_d2$target_market == origin), ]
  both$other <- ifelse(both$source_market == origin, both$target_market, both$source_market)
  flow <- tapply(both$migration_flow_estimate, both$other, sum)
  flow <- flow[names(flow) %in% live]
  langs <- strsplit(j$song_lang[1], " ")[[1]]
  off <- setNames(strsplit(L$lookup$official_languages, " "), L$lookup$market)
  same <- names(off)[vapply(off, function(o) any(o %in% langs), TRUE)]
  list(j = j, origin = origin, migrant = names(sort(flow, decreasing = TRUE))[1:5], same = setdiff(intersect(same, live), origin),
       lang_label = if (title %in% c(JOURNEY_HOOK, JOURNEY_END)) paste0(LANG_KO[[langs[1]]], "를 쓰는 나라") else sprintf("%s 공용어를 쓰는 나라", ko(origin)))
}

# 테두리(두 무리)는 처음부터 보이고, 재생하면 곡이 오른 나라가 날짜순으로 채워진다.
journey_map <- function(title) {
  g <- journey_groups(title); j <- g$j
  maxd <- max(j$day)
  fr <- do.call(rbind, lapply(0:maxd, function(f) { s <- j[j$day <= f, ]; s$frame <- f; s$size <- ifelse(f - s$day < 3, 14, 10); s }))
  fr$iso3 <- unname(iso3_of[fr$country])
  fr$hover <- sprintf("%s · %d일째 차트에 오름 (%s)", ko(fr$country), fr$day, fr$date)
  ring <- function(fig, codes, color, size, name) fig %>% add_trace(
    inherit = FALSE, type = "scattergeo", mode = "markers", locations = unname(iso3_of[codes]), locationmode = "ISO-3",
    marker = list(symbol = "circle-open", size = size, color = color, line = list(width = 3)), name = name,
    text = paste(ko(codes), "·", name), hoverinfo = "text")
  americas <- j$country[1] %in% L$lookup$market[L$lookup$un_region == "Americas"]
  geo <- if (americas) list(center = list(lon = -50, lat = 5), projection = list(type = "natural earth", scale = 1.6))
         else list(projection = list(type = "natural earth", scale = 1.05), lataxis = list(range = c(-56, 78)))
  plot_ly(fr, type = "scattergeo", mode = "markers", locations = ~iso3, locationmode = "ISO-3", frame = ~frame, ids = ~country,
          marker = list(color = SONG_COLOR, size = ~size, line = list(width = 1, color = "white")), text = ~hover, hoverinfo = "text",
          name = "곡이 차트에 오른 나라") %>%
    ring(g$migrant, RING_MIGRANT, 26, sprintf("%s 이주민이 가장 많이 오가는 5곳", ko(g$origin))) %>%
    ring(g$same, LANG_COLORS[2], 19, g$lang_label) %>%
    add_trace(inherit = FALSE, type = "scattergeo", mode = "markers", locations = unname(iso3_of[g$origin]), locationmode = "ISO-3",
              marker = list(symbol = "star", size = 18, color = "#111"), name = paste("출발:", ko(g$origin)), hoverinfo = "name") %>%
    layout(geo = modifyList(GEO_LAYOUT, c(geo, list(showframe = FALSE))), margin = list(l = 0, r = 0, t = 10, b = 0),
           legend = list(orientation = "h", y = 1.02, x = 0, yanchor = "bottom")) %>%
    animation_opts(frame = 160, transition = 0, redraw = TRUE) %>%
    animation_button(label = "▶ 재생", x = 0, y = 0, xanchor = "left", yanchor = "top") %>%
    animation_slider(currentvalue = list(prefix = "시작 후 ", suffix = "일째", font = list(size = 15)))
}

# 두 무리 중 몇 곳에 올랐는지 날짜별 계단
journey_steps <- function(title) {
  g <- journey_groups(title); j <- g$j
  days <- 0:max(j$day)
  line <- function(fig, codes, color, name) fig %>% add_trace(
    type = "scatter", mode = "lines", x = days, y = vapply(days, function(d) sum(j$country[j$day <= d] %in% codes), 0),
    line = list(shape = "hv", width = 3, color = color), name = sprintf("%s (%d곳 중)", name, length(codes)),
    hovertemplate = paste0("%{x}일째: %{y}곳<extra>", name, "</extra>"))
  plot_ly() %>% line(g$same, LANG_COLORS[2], g$lang_label) %>% line(g$migrant, RING_MIGRANT, "이주민 많이 오가는 나라") %>%
    layout(margin = list(t = 10), xaxis = list(title = "시작 후 며칠"), yaxis = list(title = "곡이 오른 나라 수", rangemode = "tozero"),
           legend = list(orientation = "h", y = -0.25, x = 0))
}

journey_summary <- function(title) {
  g <- journey_groups(title); got <- g$j$country
  p(HTML(sprintf("<b>%s</b> · %s · %s에서 %s 시작<br>120일 동안 %d개 나라 차트에 오름 · <span style='color:%s'><b>%s %d곳 중 %d곳</b></span> · <span style='color:%s'><b>이주민 많이 오가는 나라 5곳 중 %d곳</b></span>",
                 g$j$title[1], g$j$artist[1], ko(g$origin), g$j$date[g$j$day == 0][1], length(got) - 1,
                 LANG_COLORS[2], g$lang_label, length(g$same), sum(g$same %in% got), RING_MIGRANT, sum(g$migrant %in% got))))
}

# ---- 대륙별 / 언어권별 히트맵 -----------------------------------------------------------
heat_order <- function(grouping) {
  counts <- table(L$lookup[[grouping]])
  g <- if (grouping == "un_region") sort(names(counts)) else names(sort(counts, decreasing = TRUE))
  g <- c(setdiff(g, "기타"), intersect("기타", g))
  data.frame(group = g, n = as.integer(counts[g]), stringsAsFactors = FALSE)
}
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
                        colorbar = list(title = "예상의", tickvals = -3:3, ticktext = c("1/8배", "1/4배", "1/2배", "1배", "2배", "4배", "8배"))),
          text = txt, textfont = list(size = 9, color = tcol),
          hovertext = sprintf("%s → %s<br>예상의 %s배<br>나라쌍 %d개 (10개 미만은 흐린 글씨)", region_ko(d$source_group), region_ko(d$target_group), txt, d$directed_pairs),
          hoverinfo = "text") %>%
    layout(title = title, margin = list(t = 50),
           xaxis = list(title = "도착", categoryorder = "array", categoryarray = cats, tickangle = -40),
           yaxis = list(title = "출발", categoryorder = "array", categoryarray = rev(cats), automargin = TRUE)) %>%
    event_register("plotly_click")
}
# 같은 묶음끼리(대각선)와 다른 묶음 사이가 예상의 몇 배인지 (칸 값을 더해서)
heat_diag <- function(h, flow) {
  d <- h[h$flow == flow, ]
  same <- d$source_group == d$target_group
  c(same = sum(d$observed[same]) / sum(d$expected[same]), other = sum(d$observed[!same]) / sum(d$expected[!same]))
}
# 고른 칸에 든 나라쌍 중 곡이 예상보다 많이 넘어간 길
heat_cell_map <- function(cell) {
  cols <- if (cell$grouping == "un_region") c("source_region", "target_region") else c("source_language_bloc", "target_language_bloc")
  d <- pairs_d2[pairs_d2[[cols[1]]] == cell$source & pairs_d2[[cols[2]]] == cell$target & pairs_d2$chart_transition_tracks >= MIN_RATIO_TRANSITIONS, , drop = FALSE]
  d <- head(d[order(d$observed_expected_ratio, decreasing = TRUE), , drop = FALSE], 12)
  fig <- plot_ly()
  for (i in seq_len(nrow(d))) {
    k <- d$shared_official_language[i] + 1
    fig <- add_geo_route(fig, d$source_market[i], d$target_market[i], LANG_COLORS[k], 1.5 + 2 * min(d$observed_expected_ratio[i], 4), 0.8,
                         sprintf("%s → %s<br>곡: 예상의 %.1f배 (%s곡)<br>이주민 %s명<br>%s", ko(d$source_market[i]), ko(d$target_market[i]),
                                 d$observed_expected_ratio[i], fmt_int(d$chart_transition_tracks[i]), fmt_int(d$migration_flow_estimate[i]), LANG_NAMES[k]))
  }
  fig %>% layout(title = sprintf("%s → %s: 곡이 예상보다 많이 넘어간 길 %d개", region_ko(cell$source), region_ko(cell$target), nrow(d)),
                 geo = modifyList(GEO_LAYOUT, list(lataxis = list(range = c(-56, 78)))), margin = list(l = 0, r = 0, t = 45, b = 0), showlegend = FALSE)
}

# ---- 비슷한 나라쌍끼리만 비교하기 -----------------------------------------------------
# 결과 파일의 나라쌍 표를 이주민 수 다섯 묶음으로 나눠 가운데 값을 구한다 (새 모형 없음).
match_subset <- function(band, lang) {
  s <- pairs_d2
  if (band != "전체") s <- s[s$distance_band == band, , drop = FALSE]
  if (lang != "any") s <- s[s$shared_official_language == as.integer(lang), , drop = FALSE]
  s
}
match_medians <- function(d) {
  q <- factor(d$migration_quintile, levels = 1:5)
  data.frame(q = 1:5, y = as.numeric(tapply(d$observed_expected_ratio, q, median)), n = as.integer(table(q)))
}
match_chart <- function(band, lang) {
  all <- match_medians(pairs_d2)
  sel <- match_medians(match_subset(band, lang))
  lo <- tapply(pairs_d2$migration_flow_estimate, pairs_d2$migration_quintile, min); hi <- tapply(pairs_d2$migration_flow_estimate, pairs_d2$migration_quintile, max)
  ticks <- sprintf("%s<br>%s–%s명", MIGRATION_LEVELS, fmt_int(lo), fmt_int(hi))
  col <- if (lang == "1") LANG_COLORS[2] else if (lang == "0") LANG_COLORS[1] else SONG_COLOR
  fig <- plot_ly() %>%
    add_trace(type = "scatter", mode = "lines+markers", x = all$q, y = all$y, name = sprintf("아무 조건 없이 (나라쌍 %s개)", fmt_int(sum(all$n))),
              line = list(color = "#B8BEC6", width = 3, dash = "dot"), marker = list(size = 9, color = "#B8BEC6"),
              text = sprintf("아무 조건 없이<br>예상의 %.2f배 · 나라쌍 %d개", all$y, all$n), hoverinfo = "text")
  if (band != "전체" || lang != "any") {
    fig <- fig %>% add_trace(type = "scatter", mode = "lines+markers", x = sel$q, y = sel$y, name = sprintf("고른 나라쌍 (%s개)", fmt_int(sum(sel$n))),
                             line = list(color = col, width = 5), marker = list(size = 14, color = col, opacity = ifelse(sel$n >= 20, 1, 0.3)),
                             text = sprintf("고른 나라쌍<br>예상의 %.2f배 · 나라쌍 %d개%s", sel$y, sel$n, ifelse(sel$n < 20, " (적어서 흐리게)", "")), hoverinfo = "text")
  }
  if (band %in% c("전체", "가까움") && lang %in% c("any", "0")) {
    um <- pairs_d2[paste(pairs_d2$source_market, pairs_d2$target_market) %in% c("MX US", "US MX"), ]
    fig <- fig %>% add_trace(type = "scatter", mode = "markers+text", x = c(5.15, 5.15), y = um$observed_expected_ratio,
                             text = paste(ko(um$source_market), "→", ko(um$target_market)), textposition = "middle right",
                             marker = list(size = 11, color = "#111", symbol = "diamond"), name = "미국–멕시코",
                             hovertext = sprintf("%s → %s<br>이주민 %s명<br>곡: 예상의 %.2f배", ko(um$source_market), ko(um$target_market),
                                                 fmt_int(um$migration_flow_estimate), um$observed_expected_ratio), hoverinfo = "text")
  }
  fig %>% layout(margin = list(t = 20), xaxis = list(title = "두 나라 사이 이주민 수", tickvals = 1:5, ticktext = ticks, range = c(0.6, 6)),
                 yaxis = list(title = "넘어간 곡 (예상의 몇 배)", range = c(0, 3)), shapes = list(dotted_hline(1)),
                 legend = list(orientation = "h", y = 1.02, x = 0, yanchor = "bottom"))
}
# 이주민이 아주 적은 나라쌍과 아주 많은 나라쌍은 원래 얼마나 다른가
match_why <- function() {
  q <- pairs_d2$migration_quintile
  f <- function(k) c(lang = mean(pairs_d2$shared_official_language[q == k]), km = median(pairs_d2$distance_km[q == k]))
  rbind(low = f(1), high = f(5))
}

# 장면 아래 한 줄 결론
takeaway <- function(text) div(class = "alert alert-success", style = "margin-top: 10px; font-size: 16px;", strong(text))
# Data 1 쪽 코드가 쓰던 이름을 남겨 둔다.
bridge <- function(text) takeaway(text)

D2 <- if (lang_ready) d2_prepare_links(pairs_d2) else NULL

# Data 2 화면: ① 곡 하나 → ② 네트워크 → ③ 대륙 vs 언어권 → ④ 비슷한 나라쌍끼리 → ⑤ 이주민이 길을 낼 때
data2_ui <- function() {
  base <- switch_row(TRUE, TRUE, TRUE, FALSE)
  full <- switch_row(TRUE, TRUE, TRUE, TRUE)
  why <- match_why()
  muted <- function(...) p(class = "text-muted", ...)
  why_card <- function(title, v) column(6, wellPanel(h5(title), h3(sprintf("공용어 같음 %.0f%%", 100 * v[["lang"]])), p(sprintf("두 나라 거리 가운데 값 %skm", fmt_int(v[["km"]])))))
  tagList(
    h2("Data 2 · 곡은 어느 나라로 넘어갈까?"),
    div(class = "alert alert-light", style = "border:1px solid #ddd; font-size:16px;",
        "Data 1에서는 곡이 다른 나라로 퍼지는지를 봤습니다. Data 2는 퍼진다면 ", strong("어느 나라로"), " 가는지 봅니다. 이주민이 많이 오가는 나라일까요, 같은 언어를 쓰는 나라일까요?"),
    muted(TXT_SAMPLE, " · 곡이 넘어갔다 = A나라 차트에 오른 곡이 그 뒤 B나라 차트에도 처음 올랐다."),

    hr(),
    h3("① 이 곡은 어느 쪽으로 갈까?"),
    fluidRow(column(6, selectInput("journey_song", "곡 고르기 (첫 곡 말고는 규칙에 맞는 곡 331개 중 무작위 20곡)", journey_choices, width = "100%"))),
    uiOutput("journey_summary"),
    fluidRow(column(8, plotlyOutput("journey_map", height = "470px")), column(4, plotlyOutput("journey_steps", height = "470px"))),
    takeaway("▶ 재생을 눌러 보세요. 두 테두리가 겹치는 나라(스페인·멕시코·칠레·에콰도르)에는 모두 올랐습니다. 둘이 갈라지는 미국, 곧 이주민은 많지만 스페인어가 공용어가 아닌 나라에는 끝내 오르지 않았습니다. 이주민 길과 언어 길은 대부분 겹치니, 둘을 떼어 봐야 합니다."),

    hr(),
    h3("② 다른 곡들은? 강한 길만 모아 보기"),
    fluidRow(column(5, radioButtons("net_layer", NULL, c("이주민 길" = "people", "곡 길" = "songs", "둘 다 강한 길" = "both"), selected = "people", inline = TRUE)),
             column(3, sliderInput("net_n", "강한 길 몇 개", 20, 120, 60, step = 10)),
             column(4, selectInput("net_focus", "나라 하나만 보기 (지도의 점을 눌러도 됨)", c("전체" = "", d2_market_choices)))),
    plotlyOutput("net_map", height = "520px"),
    uiOutput("net_cards"),

    hr(),
    h3("③ 거리 때문일까, 언어 때문일까?"),
    radioButtons("heat_grouping", NULL, c("대륙별" = "un_region", "언어권별" = "language_bloc"), inline = TRUE),
    uiOutput("heat_cards"),
    fluidRow(column(6, plotlyOutput("heat_people", height = "460px")), column(6, plotlyOutput("heat_songs", height = "460px"))),
    uiOutput("heat_cell_ui"),
    takeaway("대륙에서 언어권으로 바꾸면 이주민 대각선은 옅어지고, 곡 대각선은 진해집니다. 이주민은 거리를, 곡은 언어를 따릅니다."),

    hr(),
    h3("④ 비슷한 나라쌍끼리만 비교하면?"),
    p("이주민이 많은 나라쌍은 원래 가깝고 말이 통하는 경우가 많습니다. 그대로 비교하면 이주민 몫이 부풀려집니다."),
    fluidRow(why_card("이주민이 아주 적은 나라쌍", why["low", ]), why_card("이주민이 아주 많은 나라쌍", why["high", ])),
    p(strong("거리와 공용어를 골라, 조건이 같은 나라쌍끼리만 비교해 보세요.")),
    fluidRow(column(6, radioButtons("match_band", "거리", c("전체", "가까움", "중간", "멂"), selected = "가까움", inline = TRUE)),
             column(6, radioButtons("match_lang", "공용어", c("상관없이" = "any", "같음" = "1", "다름" = "0"), selected = "0", inline = TRUE))),
    uiOutput("match_text"),
    plotlyOutput("match_chart", height = "440px"),
    muted("세로축 '예상의 몇 배'는 두 나라 크기만 보고 예상한 곡 수와 비교한 값이라, 나라 크기는 이미 맞춰져 있습니다."),
    takeaway(sprintf("나라 크기·거리·대륙·공용어를 한꺼번에 맞춰 계산하면, 이주민이 10배 많을 때 곡은 %s → %s. 줄지만 남습니다.",
                     times(base$transitions_multiplier_for_10x_migration), times(full$transitions_multiplier_for_10x_migration))),

    hr(),
    h3("⑤ 이주민이 길을 낼 때"),
    p("미국에서 시작한 스페인어 곡입니다. 부른 사람은 미국의 멕시코계 밴드 Eslabon Armado. 미국 공용어는 영어라서 '공용어'로만 보면 언어 길이 없는 곳이고, ④에서도 미국 → 멕시코는 예상의 절반쯤밖에 곡이 넘어가지 않는 길이었습니다."),
    uiOutput("journey_end_summary"),
    fluidRow(column(8, plotlyOutput("journey_end_map", height = "470px")), column(4, plotlyOutput("journey_end_steps", height = "470px"))),
    takeaway("미국 공용어는 영어지만, 미국에 사는 멕시코계 이주민은 스페인어를 씁니다. 그 사람들이 만든 스페인어 곡은 다음 날 멕시코로, 이어서 스페인어 나라들로 갔습니다. 이주민이 공용어로는 보이지 않는 언어 길을 만든 셈입니다."),

    hr(),
    div(class = "alert alert-info", style = "font-size: 17px;",
        strong("곡이 넘어가는 길은 언어가 먼저 정하고, 이주민은 그 길을 조금 넓힙니다.")),
    muted(TXT_CAUSAL, " 차트가 늦게 생긴 나라를 빼고 다시 계산해도 결론은 같습니다.")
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
    p(sprintf("Each point shows the percentage of our 12 labelled shoe photos classified correctly at that K. The grey line repeats the check on the 2,000 catalogue photos: each one is searched against the other 1,999. The dashed line marks the default K = %d.", DEFAULT_K)),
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

  # [최상위 탭 3] Data 2: 곡은 어느 나라로 넘어갈까?
  tabPanel(
    "Data 2 · Migration & Language",
    if (lang_ready) data2_ui() else tagList(
      h3("Data 2 결과 파일을 찾을 수 없습니다."),
      p("analysis_data/02_derived/migration_network/language_analysis/의 CSV와 chart_similarity/country_pair_chart_similarity_summary.csv가 필요합니다.")),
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
    tableOutput("ai_reflection"),
    h3("Contribution"),
    tableOutput("ai_contribution")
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

  # 슬라이더를 끄는 동안 오는 중간 값은 건너뛰고, 멈춘 뒤 0.25초 후 한 번만 계산한다 (속도 개선).
  K <- debounce(reactive({ req(input$K); as.integer(input$K) }), 250)

  # 사용자가 고른 사진의 경로, 실제 라벨, 제외할 id, 표시 이름을 통일된 list로 만든다.
  # reactive() 안에서 읽은 input이 바뀌면 이 코드가 자동으로 다시 실행된다.
  selected <- reactive({
    if (input$src == "catalogue") {
      # 카탈로그 id가 유효한지 검사하고 metadata에서 해당 행을 찾는다.
      id <- as.integer(input$cat_id)
      # need()의 조건을 만족하지 않으면 해당 출력 계산을 멈추고 안내를 표시한다.
      validate(need(!is.na(id) && id >= 1 && id <= 2000, "Choose id 1-2000."))
      row <- match(id, metadata$id)
      list(path = catalog_paths[row], row = row, label = metadata$category[row], exclude = id,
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
    # 카탈로그 사진은 캐시에 저장한 픽셀을 그대로 쓰고 파일을 다시 읽지 않는다.
    if (!is.null(info$row)) catalogue_pixels(info$row) else read_shoe(info$path)
  })

  # 사진이 바뀔 때만 모든 K의 거리를 한 번 계산한다. K를 바꾸면 여기는 다시 실행되지 않는다.
  selected_pc <- reactive({
    info <- selected()
    req(!is.null(info))
    photo_cum(selected_x(), if (is.null(info$row)) NA_integer_ else info$row)
  })

  # 현재 K로 Top 5, 예측, 정답 여부를 한 번 계산해 여러 output에서 공유한다.
  result <- reactive({
    info <- selected()
    req(!is.null(info))
    match_at_k(selected_pc(), K(), info$label)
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
    plot_shoe(reconstruct(x, K()), sprintf("Rebuilt (K=%d)", K()))
    plot_shoe(catalogue_pixels(r$top$row[1]), sprintf("Best: %04d (%s)", r$top$id[1], r$top$category[1]))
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
      plot_shoe(catalogue_pixels(top$row[i]), image_title)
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
  }, res = 110) %>% bindCache("mean_shoe")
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
  }, res = 110) %>% bindCache(input$n_eigenshoes)

  # 선택 사진의 첫 K개 PCA 점수를 막대그래프로 표시한다.
  # 이 K개 숫자가 실제 거리 계산에 사용된다.
  output$score_bars <- renderPlot({
    # 업로드 사진이 아직 없으면 PCA 점수를 계산하지 않는다.
    req(!is.null(selected()))
    z <- query_scores(selected_x(), K())
    d <- data.frame(PC = seq_along(z), Score = z, Direction = ifelse(z >= 0, "Positive", "Negative"))
    print(ggplot(d, aes(PC, Score, fill = Direction)) + geom_col(width = .82) +
      geom_hline(yintercept = 0) +
      labs(x = "Principal component", y = "Score"))
  }, res = 110)

  # 서로 다른 K로 복원한 사진을 비교해 K의 영향을 시각화한다.
  output$rebuild_plot <- renderPlot({
    x <- selected_x()
    # 작은 K부터 최대 K까지 넓게 비교하고, 기본 K와 현재 선택값도 포함한다.
    ks <- unique(sort(c(1L, 10L, 25L, DEFAULT_K, 70L, 100L, K())))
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
    req(K())
    # PC1부터 각 PC까지 설명 분산을 차례대로 더한다.
    cumulative <- cumsum(catalog$explained)
    sprintf("K = %d: cumulative explained variance = %.2f%%", K(), 100 * cumulative[K()])
  })

  # 선택한 K와 관계없이 전체 100개 PC의 누적 곡선을 그리고 현재 위치를 강조한다.
  output$cumulative_variance <- renderPlot({
    # 슬라이더의 K값이 준비된 뒤 계산한다.
    req(K())
    # 가로축의 PC 개수와 세로축의 누적 설명 분산을 표로 만든다.
    d <- data.frame(K = seq_along(catalog$explained), Variance = cumsum(catalog$explained))
    k <- K()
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
  # 팀 사진의 K별 정확도는 앱이 시작될 때 한 번 계산해 둔 team_accuracy_df를 쓴다 (속도 개선).
  our_k_accuracy <- reactive({
    validate(need(!is.null(team_accuracy_df), "No labelled team photos yet."))
    team_accuracy_df
  })

  output$our_k_accuracy_summary <- renderText({
    d <- our_k_accuracy()
    default <- d[d$K == DEFAULT_K, ]
    best_accuracy <- max(d$Accuracy)
    best_k <- d$K[d$Accuracy == best_accuracy]
    team_line <- sprintf(
      "Across %d team photos: K = %d classified %d/%d correctly (%.1f%%). Highest accuracy: %.1f%% at K = %s.",
      default$Total, DEFAULT_K, default$Correct, default$Total,
      100 * default$Accuracy, 100 * best_accuracy, paste(best_k, collapse = ", ")
    )
    if (is.null(catalog_loo)) return(team_line)
    # 카탈로그 2,000장: 한 장씩 빼고 나머지로 맞혔을 때의 정확도
    c_best <- catalog_loo$K[which.max(catalog_loo$Accuracy)]
    paste(team_line, sprintf(
      "Catalogue check (each of the 2,000 catalogue photos searched against the other 1,999): K = %d gives %.1f%%, the highest is %.1f%% at K = %d.",
      DEFAULT_K, 100 * catalog_loo$Accuracy[DEFAULT_K], 100 * max(catalog_loo$Accuracy), c_best))
  })

  output$our_k_accuracy_plot <- renderPlot({
    d <- our_k_accuracy()
    default <- d[d$K == DEFAULT_K, ]
    # 카탈로그 곡선이 있으면 팀 사진 곡선과 함께 그려 K 선택을 두 자료로 비교한다.
    both <- rbind(
      data.frame(K = d$K, Accuracy = d$Accuracy, Source = sprintf("Our %d team photos", default$Total)),
      if (!is.null(catalog_loo)) data.frame(K = catalog_loo$K, Accuracy = catalog_loo$Accuracy, Source = "2,000 catalogue photos")
    )
    print(
      ggplot(both, aes(K, Accuracy, colour = Source)) +
        geom_line(linewidth = 1) +
        geom_point(data = both[both$Source != "2,000 catalogue photos", ], size = 1.8) +
        scale_colour_manual(values = setNames(c("#3478A5", "#7A8A99"), c(sprintf("Our %d team photos", default$Total), "2,000 catalogue photos")), name = NULL) +
        geom_vline(xintercept = DEFAULT_K, linetype = "dashed", colour = "#B64B24") +
        geom_point(data = default, aes(K, Accuracy), inherit.aes = FALSE, colour = "#B64B24", size = 3) +
        scale_x_continuous(limits = c(1, max_pcs), breaks = c(1, 20, 40, 60, 80, 100)) +
        scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
        labs(x = "Number of principal components (K)",
             y = "Share classified correctly",
             caption = sprintf("Dashed line and orange point: default K = %d", DEFAULT_K)) +
        theme_minimal(base_size = 12) + theme(legend.position = "top")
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
    # 앱 시작 때 읽고 계산해 둔 사진을 꺼내 현재 K의 열만 쓴다.
    s <- team_set[[info$file]]
    list(info = info, x = s$x, result = match_at_k(s$pc, K(), info$category))
  })

  # 카테고리가 파일명에 적힌 팀 사진을 현재 K로 하나씩 예측한다.
  # 같은 결과를 정확도 문장과 전체 결과 표에서 함께 사용한다.
  team_results <- reactive({
    # 파일명에서 올바른 정답 종류를 얻은 팀 사진만 평가한다.
    labelled <- our_info[!is.na(our_info$category), , drop = FALSE]
    # need()의 조건을 만족하지 않으면 해당 출력 계산을 멈추고 안내를 표시한다.
    validate(need(nrow(labelled) > 0, "No labelled team photos yet."))

    # 미리 계산한 K별 예측에서 현재 K의 예측만 꺼낸다 (사진을 다시 읽지 않는다).
    rows <- lapply(seq_len(nrow(labelled)), function(i) {
      predicted <- team_set[[labelled$file[i]]]$prediction[K()]
      data.frame(
        Photo = labelled$file[i],
        Actual = labelled$category[i],
        Predicted = predicted,
        Result = if (identical(predicted, labelled$category[i])) "Correct" else "Incorrect",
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
      K(), correct_n, total_n, accuracy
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
        team_set[[photo_row]]$x,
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
    plot_shoe(reconstruct(b$x, K()), sprintf("Rebuilt (K=%d)", K()))
    plot_shoe(
      catalogue_pixels(b$result$top$row[1]),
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

  # ---- Data 2: 곡은 어느 나라로 넘어갈까? ---------------------------------------------
  # ① 곡 하나 따라가기
  output$journey_summary <- renderUI({ req(lang_ready, input$journey_song); journey_summary(input$journey_song) })
  output$journey_map <- renderPlotly({ req(lang_ready, input$journey_song); journey_map(input$journey_song) })
  output$journey_steps <- renderPlotly({ req(lang_ready, input$journey_song); journey_steps(input$journey_song) })

  # ② 네트워크
  output$net_map <- renderPlotly({
    req(lang_ready, input$net_layer, input$net_n)
    d2_network(D2, input$net_layer, input$net_n, if (is.null(input$net_focus)) "" else input$net_focus)
  })
  observeEvent(event_data("plotly_click", source = "net_map"), {
    e <- event_data("plotly_click", source = "net_map")
    if (!is.null(e$customdata) && e$customdata[[1]] %in% d2_markets)
      updateSelectInput(session, "net_focus", selected = if (identical(input$net_focus, e$customdata[[1]])) "" else e$customdata[[1]])
  })
  output$net_cards <- renderUI({
    f <- input$net_focus
    if (!isTruthy(f)) return(p(class = "text-muted", "버튼으로 이주민 길과 곡 길을 바꿔 보고, 나라 점을 눌러 보세요. 예: 멕시코"))
    near <- function(layer) { d <- d2_focus_links(D2, layer, f); paste(sprintf("%s%s", ko(ifelse(d$a == f, d$b, d$a)), ifelse(d$shared_official_language == 1, "*", "")), collapse = ", ") }
    div(class = "alert alert-light", style = "border:1px solid #ddd;",
        HTML(sprintf("<b>%s</b>의 강한 길 %d개씩 (* = 공용어 같음)<br>이주민: %s<br>곡: %s", ko(f), D2_FOCUS_N, near("people"), near("songs"))))
  })

  # ③ 대륙별 / 언어권별 히트맵 (칸을 누르면 그 칸의 길을 지도로)
  heat_cell <- reactiveVal(NULL)
  heat_data <- reactive({
    req(lang_ready, input$heat_grouping)
    L$heat[L$heat$grouping == input$heat_grouping & !L$heat$shared_language_pairs_excluded, , drop = FALSE]
  })
  output$heat_people <- renderPlotly(heat_figure(heat_data(), "people", heat_order(input$heat_grouping), "이주민", "heat_people"))
  output$heat_songs <- renderPlotly(heat_figure(heat_data(), "songs", heat_order(input$heat_grouping), "곡", "heat_songs"))
  output$heat_cards <- renderUI({
    h <- heat_data(); pe <- heat_diag(h, "people"); so <- heat_diag(h, "songs")
    unit <- if (input$heat_grouping == "un_region") "대륙" else "언어권"
    card <- function(title, color, v) column(6, wellPanel(
      h5(span(style = sprintf("color:%s; font-weight:700;", color), "■ "), title),
      h3(sprintf("같은 %s끼리 %.1f배", unit, v[["same"]])), p(class = "text-muted", sprintf("다른 %s 사이 %.1f배 · 차이 %.1f배", unit, v[["other"]], v[["same"]] / v[["other"]]))))
    fluidRow(card("이주민", PEOPLE_COLOR, pe), card("곡", SONG_COLOR, so))
  })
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
    if (is.null(cell) || cell$grouping != input$heat_grouping) return(p(class = "text-muted", "칸을 누르면 그 칸에 든 길이 지도에 나옵니다."))
    plotlyOutput("heat_cell_map", height = "420px")
  })
  output$heat_cell_map <- renderPlotly({ cell <- heat_cell(); req(cell); heat_cell_map(cell) })

  # ④ 비슷한 나라쌍끼리만 비교
  output$match_chart <- renderPlotly({ req(lang_ready, input$match_band, input$match_lang); match_chart(input$match_band, input$match_lang) })
  output$match_text <- renderUI({
    req(lang_ready, input$match_band, input$match_lang)
    a <- match_medians(pairs_d2); s <- match_medians(match_subset(input$match_band, input$match_lang))
    if (input$match_band == "전체" && input$match_lang == "any")
      return(h4(HTML(sprintf("아무 조건 없이: 이주민이 아주 적은 나라쌍 <b>%.2f배</b> → 아주 많은 나라쌍 <b>%.2f배</b>", a$y[1], a$y[5]))))
    h4(HTML(sprintf("고른 나라쌍: <b>%.2f배 → %.2f배</b> <span class='text-muted' style='font-size:14px;'>(아무 조건 없이 %.2f배 → %.2f배)</span>", s$y[1], s$y[5], a$y[1], a$y[5])))
  })

  # ⑤ 이주민이 길을 낼 때
  output$journey_end_summary <- renderUI({ req(lang_ready); journey_summary(JOURNEY_END) })
  output$journey_end_map <- renderPlotly({ req(lang_ready); journey_map(JOURNEY_END) })
  output$journey_end_steps <- renderPlotly({ req(lang_ready); journey_steps(JOURNEY_END) })

  # ---- AI 탭의 정적 표 ------------------------------------------------------
  # 팀이 실제로 수행한 AI 활용과 검토 내용을 표로 표시한다.
  output$ai_table <- renderTable(data.frame(
    Tab = c("Shoe Search", "Explain PCA", "Our Shoes", "Data 1 · Stay or Spread", "Data 2 · Migration & Language"),
    `What AI did` = c(
      "AI generated the code for image preprocessing, PCA-based similarity search, Top 5 matching, and category prediction.",
      "AI generated the code for the required PCA visualizations in Steps 1–6 and the additional cumulative explained variance graph.",
      "AI generated the code for image preprocessing, PCA-based similarity search, Top 5 matching, category prediction, and team test accuracy visualization.",
      "AI implemented code for data preprocessing, PCA, regression analysis, and predictive modelling, and reorganised the Data 1 results around three research questions. It also implemented visualisations, including audio feature PCA scatter plots, and wrote scripts to integrate the analysis results into the app.",
      "AI implemented the side-by-side people/song flow maps, the control-switch partial-regression plot whose regression line changes with the selected controls, the migration × official-language line chart, clickable people-vs-song heatmaps by region and language bloc, the stream-group comparison and the chart-similarity control ladder."
    ),
    `What we did` = c(
      "We unpacked the end-to-end PCA code using the concepts learned in class and verified each stage. To make the prediction process easier to understand, we added Top 5 images, category-vote and tie-break explanations, reorganized the results, and compared K values using our team photos before choosing K=42 as the default.",
      "We followed the instructor’s requirements for Steps 1–6. After discussing visualization options with our teammates, we chose to add a cumulative explained variance graph to help users understand how much variation is retained as K increases.",
      "We collected 12 real shoe photos and tested K values from 1 to 100. Although K=42 achieved the highest category classification accuracy (83.3%), we discovered that some Best Matches looked visually different from the input shoes. Through this observation, we identified a limitation of the model, as classification accuracy alone does not fully reflect visual similarity.",
      "We formulated research questions on songs’ entry into country charts, international diffusion, and audio features, selected datasets, defined diffusion events, and designed statistical analysis methods. We also analysed the audio dataset, selected appropriate visualisations, derived key insights, and refined the app’s UI design.",
      "We questioned the first result, checked whether the yearly rise was caused by markets without charts, added shared official language as a control, chose controlled figures, and interpreted QAP as an association, not a causal effect."
    ), check.names = FALSE
  ))
  # Individual contributions summarised from the members' existing reflections.
  output$ai_contribution <- renderTable({
    contributions <- c(
      "Juwon Lee" = "Reviewed the PCA-based shoe-search code and checked each processing step. Added Top 5 shoe images and category votes, compared different K values using the team photos, and evaluated the difference between category accuracy and visual similarity.",
      "Jiwon Hyung" = "Developed the Data 1 EDA and research findings pages with AI coding support. Selected the main visualisations, checked filter behaviour and displayed values against stored results, and organised the research storyline. Revised the layout, graph labels, song-pair comparisons and limitations section to make the results easier to follow.",
      "Seungyeon Yoo" = "Worked on Data 1 research questions and the analysis of high-dimensional audio features. Reviewed PCA, regression and predictive modelling results, assessed the difference between statistical associations and predictive improvement, and interpreted the audio findings.",
      "Moona Cho" = "Refined the chart-persistence and country-diffusion research questions. Reviewed comparisons with controls for first-day streams, first market, artist history and label; investigated the low-stream subgroup; and checked confounding and the wording used to interpret results.",
      "Kamelia Daddi" = "Due to illness, I was unable to participate in this assignment."
    )
    data.frame(Member = team_members, Contribution = unname(contributions[team_members]), check.names = FALSE)
  }, rownames = FALSE)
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
          "Our first question was whether songs that stay longer on a chart reach more countries. In Project 2, we compared only the number of countries without considering other variables, and we were told that the answer was too obvious. To address this feedback, we introduced confounding variables: first-day streams, first market, artist history, and label. We then found that the association between the number of days on the chart and spread to other countries was much weaker than it first looked.",
          "I became curious about the underdogs, songs in the bottom 25% of streams, so I looked at them, and the result showed that they reached other countries 2.4 times more often. I was ready to use it, but it felt wrong that songs with few streams reached other countries so much more often. Based on our earlier experience, I started to wonder whether this result also had confounders. I first suspected that the group was simply small, and then realised that AI had not controlled for confounding variables, so the comparison was not fair.",
          "AI is not always right, so even an impressive result needs to be checked against the data and what we learned in class. I also noticed that AI often used vague expressions, such as songs that were \"already big\", and I asked what they meant. Turning such expressions into plain wording that other people can understand is an important part of the work.",
          sep = "\n\n"
        ),
        ifelse(
          team_members == "Jiwon Hyung",
          paste(
            "AI helped me implement the Data 1 EDA and research findings in R Shiny. I used it to write visualisation code and fix errors, but I had to decide which graphs to show and what to emphasise. Including every explanation and graph suggested by AI made the main message harder to follow, so I revised the pages several times to focus on the research questions.",
            "Through this process, I learned that presenting results clearly and accurately is just as important as creating graphs. Even with the same data, interpretations can change depending on the observation period and how each measure is defined. Rather than accepting AI explanations as they were, I needed to check the calculations and results. I learned to use AI as a tool for implementation while taking responsibility for understanding and interpreting the analysis myself.",
            sep = "\n\n"
          ),
          ifelse(
            team_members == "Seungyeon Yoo",
          paste(
            "AI was helpful in developing our application, especially for data preprocessing, PCA, regression analysis, predictive modelling, and data visualisation. However, we had to carefully review whether the analysis methods and visualisations generated by AI were appropriate for our research questions.",
            "For Data 1, we formulated our own research questions, selected datasets, designed statistical analysis methods, and interpreted the results. While analysing high-dimensional audio features, I learned that variables that explain a large proportion of variance do not necessarily explain a song’s popularity or international diffusion. I also learned that statistically significant relationships do not always lead to better predictive performance.",
            "Through this project, I realised that meaningful analysis requires more than implementing code or finding significant results. Choosing appropriate analytical methods, interpreting unexpected findings, and connecting different analyses into a coherent storyline are equally important. Ultimately, I learned to use AI as a supporting tool while maintaining independent analytical judgement and critically evaluating its outputs.",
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
  
