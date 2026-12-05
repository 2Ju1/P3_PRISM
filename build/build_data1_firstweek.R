# Data 1의 '첫 주' 분석(RQ 1–3) 결과만 모아 shiny/data1/data1_firstweek.rds 하나로 만든다.
# 입력: 기존 신곡 분석 앱 폴더(spotify_merged)의 data/processed, data/team, R/ 함수
# 실행: P3_PRISM 폴더에서  Rscript build/build_data1_firstweek.R "spotify_merged 폴더 경로"
args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) stop("기존 분석 폴더(spotify_merged) 경로를 입력하세요.")
src <- args[1]
out <- file.path(normalizePath("shiny/data1", mustWork = TRUE), "data1_firstweek.rds")
setwd(src)
source("R/analysis.R", encoding = "UTF-8")
source("R/team.R", encoding = "UTF-8")

read_data <- function(f) read.csv(file.path("data/processed", f), fileEncoding = "UTF-8", na.strings = "")
songs <- read_data("songs.csv")
songs$d0 <- as.Date(songs$d0)
songs$label[is.na(songs$label) | songs$label == ""] <- "UNKNOWN"
songs$log_streams <- log(songs$day1_streams)
songs$log_prior <- log1p(songs$prior_songs_90)
stay <- factor(ifelse(songs$active_days <= 3, "1–3일", "4–7일"), c("1–3일", "4–7일"))

groups <- data.frame(group = levels(stay), n = as.integer(table(stay)),
                     mean = as.numeric(tapply(songs$new_countries_8_90, stay, mean)),
                     any_new = as.numeric(tapply(songs$new_countries_8_90 > 0, stay, mean)))

same <- common_sample(songs)
models <- run_models(same)
models$model <- as.character(models$model)
quiet <- common_sample(songs[songs$new_countries_2_7 == 0, ])
quiet_fit <- run_models(quiet)[4, c("est", "lo", "hi")]
early <- data.frame(spread = c(FALSE, TRUE),
                    n = c(sum(songs$new_countries_2_7 == 0), sum(songs$new_countries_2_7 > 0)),
                    any_new = as.numeric(tapply(songs$new_countries_8_90 > 0, songs$new_countries_2_7 > 0, mean)))

message("예측 검증 계산 중 (1–2분)")
a <- run_auc(same)

# 팀의 전체 곡 분석
recon <- read_team("reconstruction.csv")
recon <- recon[recon$population == "all34008", c("duration_group", "tracks", "mean_markets", "median_markets")]
recon <- recon[match(c("1-7", "8-30", "31-60", "61-90"), recon$duration_group), ]
spread <- read_team("spread_curve.csv")
rq1 <- effect_rows(read_team("model_effects.csv"), "RQ1", "duration_7_to_30_days")
rq1 <- rq1[match(c("A", "A0", "D"), rq1$stage), c("stage", "effect", "ci_low", "ci_high", "n")]
stopifnot(nrow(recon) == 4, !anyNA(recon$tracks), !anyNA(rq1$effect))

saveRDS(list(
  n = nrow(songs), zero_share = mean(songs$new_countries_8_90 == 0), period = range(songs$d0),
  groups = groups, early = early,
  models = models, n_same = nrow(same), n_artists = length(unique(same$artist_id)),
  quiet_fit = quiet_fit, n_quiet = nrow(quiet),
  auc = a$tab, gain = a$gain, n_auc = a$n, events = a$events,
  recon = recon, spread = spread, rq1_team = rq1
), out, compress = "xz")
cat("saved", out, file.size(out), "bytes\n")
