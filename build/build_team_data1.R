# 팀 앱(PRISM_Project2_deploy) Data 1 탭에 필요한 결과만 모아 작은 파일 하나로 만든다.
# 새 모형을 적합하지 않는다. P3/data(저장된 분석 결과)와 P3/data1_audio/data(음향 분석 결과)를 읽어 고르기만 한다.
# 실행: 분석 결과 원본이 있는 지원/P3 폴더에서  Rscript ../../P3_PRISM/build/build_team_data1.R
# 결과는 P3_PRISM/shiny/data1 (R용 .rds) 과 P3_PRISM/streamlit/data1 (Python용 CSV/JSON) 두 곳에 같은 내용으로 쓴다.
set.seed(1208)
team_dir <- file.path("..", "..", "P3_PRISM")
out_dir <- file.path(team_dir, "shiny", "data1")
dir.create(out_dir, showWarnings = FALSE)

# ---- 1. 곡 표 (2017–2018, 처음 90일을 모두 관측한 34,008곡) -------------------
s <- readRDS("data/songs.rds")
f <- as.data.frame(readRDS("data/core/cp2__early_future_relations.rds"))
f <- f[f$observation_days == 1, c("song_id", "future_active_days", "future_additional_markets")]
s <- merge(s, f, by = "song_id")
songs <- data.frame(
  id = s$song_id,
  title = s$track_name,
  artist = gsub("|", ", ", s$artist_names, fixed = TRUE),
  first_date = s$first_date,
  first_country = toupper(s$first_country),  # 첫날 한 나라에서만 시작한 곡만 값이 있다
  markets1 = s$markets1,                      # 첫날 들어간 나라 수
  rank1 = s$rank1,                            # 첫날 순위 (0 = 1위, 1 = 꼴찌)
  first_rank = s$first_rank,                  # 한 나라에서 시작한 곡의 첫날 실제 순위
  days_after = s$future_active_days,          # 2–90일 중 차트에 있던 날 수 (최대 89)
  new_after = s$future_additional_markets,    # 첫날 뒤 새로 들어간 나라 수
  stringsAsFactors = FALSE)

# ---- 2. 비교할 두 곡 (첫날 같은 나라 한 곳에서, 비슷한 순위로 시작) ---------------
# 같은 곡이 URI 여러 개로 나뉜 경우가 있어(리믹스·재발매), 곡명 대신 song_id로 고정한다.
# 아래 곡들은 모두 첫날 미국 차트 한 곳에서만 시작했다.
#  11569 Bodak Yellow (Cardi B, 2017-07-20)       vs 9740 When It Rains It Pours (Luke Combs, 2017-08-15)
#  25275 Plain Jane (A$AP Ferg, 2017-08-26)        vs  883 Love Scars (Trippie Redd, 2017-09-02)
pairs <- data.frame(
  label = c("Bodak Yellow (Cardi B) vs When It Rains It Pours (Luke Combs)",
            "Plain Jane (A$AP Ferg) vs Love Scars (Trippie Redd)"),
  spread = c(11569, 25275), stay = c(9740, 883), stringsAsFactors = FALSE)
stopifnot(all(c(pairs$spread, pairs$stay) %in% s$song_id), all(s$markets1[match(c(pairs$spread, pairs$stay), s$song_id)] == 1))

# 마지막 장면(Data 2로 넘어가기)에서 고를 곡: 한 나라에서 시작해 '몇 주에 걸쳐' 퍼진 곡.
# 전 세계 동시 발매곡은 시차 때문에 뉴질랜드·일본이 하루 먼저 잡혀 '한 나라 출발'처럼 보이므로,
# 새로 들어간 나라의 절반 이상이 8일째 이후에 들어간 곡만 고른다.
fm <- readRDS("data/first_markets.rds")
late_share <- tapply(fm$lag_day[fm$lag_day > 0] >= 7, fm$song_id[fm$lag_day > 0], mean)
single <- songs[!is.na(songs$first_country) & songs$markets1 == 1 & songs$new_after >= 10, ]
single <- single[single$id %in% as.numeric(names(late_share)[late_share >= 0.5]), ]
top_spread <- head(single$id[order(-single$new_after, single$id)], 10)
bridge_ids <- unique(c(pairs$spread, top_spread))
show_ids <- unique(c(pairs$spread, pairs$stay, bridge_ids))

entries <- fm[fm$song_id %in% show_ids & fm$lag_day <= 89, c("song_id", "country", "lag_day")]
entries$country <- toupper(as.character(entries$country))

# ---- 3. 첫날 순위와 이후 성과 (저장된 조정 결과) ----------------------------------
cv <- as.data.frame(readRDS("data/cp3__adjusted_curves.rds"))
curves <- cv[cv$rq %in% c("RQ2", "RQ3") & cv$timing == 1 & cv$part == "mean",
             c("rq", "stage", "value", "estimate", "ci_low", "ci_high")]
curves$rq <- as.character(curves$rq); curves$stage <- as.character(curves$stage)

e <- as.data.frame(readRDS("data/cp3__model_effects.rds"))
e <- e[e$rq %in% c("RQ2", "RQ3") & e$timing == 1 & e$part == "mean" & e$contrast == "rank_0.8_to_0.2" &
         ((e$scenario == "primary" & e$stage %in% c("B", "C", "D")) | e$scenario == "expanded_past"),
       c("rq", "stage", "scenario", "effect", "ci_low", "ci_high", "n")]
e$step <- ifelse(e$scenario == "expanded_past", "E", as.character(e$stage))
e$rq <- as.character(e$rq)
effects <- e[, c("rq", "step", "effect", "ci_low", "ci_high", "n")]

# ---- 4. 맞히기 결과 (3.4만 곡: 시간상 뒤 곡으로 확인한 저장 결과) -------------------
a <- readRDS("data/auc_results.rds")$tab
predict_big <- data.frame(model = a$model, score = a$validation_auc, stringsAsFactors = FALSE)
split <- as.data.frame(readRDS("data/prediction_split_summary.rds"))

# ---- 5. 음향 (음향 자료가 붙은 1,037곡) -------------------------------------------
ad <- file.path("data1_audio", "data")
au <- read.csv(gzfile(file.path(ad, "songs_v2.csv.gz")), stringsAsFactors = FALSE)
audio <- data.frame(title = au$track_name, artist = au$artist_name, expanded = au$expanded,
                    new_after = au$new_countries_8_90, one_country = au$countries_first_7d == 1,
                    au[, paste0("PC", 1:5)], stringsAsFactors = FALSE)
variance <- read.csv(file.path(ad, "variance.csv"))
audio_cv <- read.csv(file.path(ad, "cv_results_v2.csv"), stringsAsFactors = FALSE)
audio_cv_single <- read.csv(file.path(ad, "cv_results_single_v2.csv"), stringsAsFactors = FALSE)
audio_summary <- jsonlite::fromJSON(file.path(ad, "summary_v2.json"))

markets59 <- toupper(levels(fm$country))
bundle <- list(songs = songs, pairs = pairs, bridge_ids = bridge_ids, entries = entries, markets59 = markets59, curves = curves, effects = effects,
               predict_big = predict_big, split = split,
               audio = audio, variance = variance, audio_cv = audio_cv, audio_cv_single = audio_cv_single,
               audio_counts = list(chart_tracks = audio_summary$chart_tracks, matched = audio_summary$matched_tracks,
                                   n = nrow(audio), raw_features = audio_summary$raw_features))
saveRDS(bundle, file.path(out_dir, "data1_story.rds"), compress = "xz")
cat("saved", file.path(out_dir, "data1_story.rds"), file.size(file.path(out_dir, "data1_story.rds")), "bytes\n")

# ---- 6. 같은 묶음을 Streamlit(24_Streamlit_Lab)용 CSV/JSON으로도 쓴다 ----------------------
py_dir <- file.path(team_dir, "streamlit", "data1")
dir.create(py_dir, showWarnings = FALSE)
w <- function(x, name) {
  if (grepl("\\.gz$", name)) { con <- gzfile(file.path(py_dir, name), "w"); on.exit(close(con)); write.csv(x, con, row.names = FALSE, fileEncoding = "UTF-8") }
  else write.csv(x, file.path(py_dir, name), row.names = FALSE, fileEncoding = "UTF-8")
}
w(songs, "songs.csv.gz"); w(pairs, "pairs.csv"); w(entries, "entries.csv"); w(curves, "curves.csv"); w(effects, "effects.csv")
w(predict_big, "predict_big.csv"); w(split[, c("role", "n")], "split.csv"); w(audio, "audio.csv.gz"); w(variance, "variance.csv")
w(audio_cv, "audio_cv.csv"); w(audio_cv_single, "audio_cv_single.csv")
jsonlite::write_json(list(bridge_ids = bridge_ids, markets59 = markets59, audio_counts = bundle$audio_counts),
                     file.path(py_dir, "meta.json"), auto_unbox = TRUE)
cat("saved Streamlit files in", py_dir, "\n")
