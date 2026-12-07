# Data 2 ④ 확인용: 출발·도착 나라 고정효과를 넣은 계산 (공용어가 다른 나라쌍, 거리별, 곡 종류별)
# 이주민이 10배 많을 때 곡이 몇 배 넘어가는지와 95% 범위. 같은 나라가 여러 쌍에 들어가는 점은 반영하지 못해 범위가 좁게 나올 수 있다.
# shiny 폴더에서 실행:  Rscript ../build/build_data2_fe.R   → shiny/data2/fe_results.csv, streamlit/data2/fe_results.csv
p <- read.csv("analysis_data/02_derived/migration_network/language_analysis/language_pair_features.csv")
h <- read.csv(file.path("data2", "pair_home.csv"))
p <- merge(p, h[, c("source_market", "target_market", "obs_c", "home_c")]); p$pass_c <- p$obs_c - p$home_c
p$lm <- log10(p$migration_flow_estimate + 1)
out <- do.call(rbind, lapply(c("obs_c", "pass_c", "home_c"), function(y) do.call(rbind, lapply(c(Near = "가까움", Mid = "중간", Far = "멂"), function(b) {
  d <- p[p$shared_official_language == 0 & p$distance_band == b, ]
  f <- suppressWarnings(glm(as.formula(paste(y, "~ lm + factor(source_market) + factor(target_market)")), family = quasipoisson, data = d))
  s <- coef(summary(f))["lm", ]
  data.frame(songs = y, distance = names(which(c(Near = "가까움", Mid = "중간", Far = "멂") == b)), pairs = nrow(d),
             times = 10^s[[1]], low = 10^(s[[1]] - 1.96 * s[[2]]), high = 10^(s[[1]] + 1.96 * s[[2]]))
}))))
for (o in c(file.path("data2", "fe_results.csv"), file.path("..", "streamlit", "data2", "fe_results.csv"))) write.csv(out, o, row.names = FALSE)
print(out, digits = 3)
