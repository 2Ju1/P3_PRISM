# PCA 캐시 두 개를 미리 만든다 (앱을 올리기 전에 한 번 실행).
#   shiny/cache/pca_model.rds            : PCA 모델 + 전처리 픽셀 (앱이 없으면 스스로 만든다)
#   shiny/cache/catalog_loo_accuracy.rds : 카탈로그 2,000장으로 본 K별 정확도
# 실행: P3_PRISM 폴더에서  Rscript build/build_pca_cache.R
# 카탈로그 사진이나 PCA 설정이 바뀌면 지문이 달라져 앱이 옛 결과를 쓰지 않는다. 그때 다시 실행한다.
setwd("shiny")
suppressMessages(source("app.R", encoding = "UTF-8"))   # 모델 캐시를 읽거나 만든다

# 카탈로그 사진 한 장씩: 자기 자신을 빼고 나머지 1,999장에서 Top 5를 찾아 K=1~100의 예측을 만든다.
# (PCA 방향은 2,000장 전체로 만든 것을 그대로 쓴다. 예측만 자기 자신을 뺀다.)
t0 <- Sys.time()
n <- nrow(catalog$scores)
correct <- matrix(FALSE, n, max_pcs)
for (i in seq_len(n)) {
  pc <- photo_cum(catalogue_pixels(i), exclude_row = i)
  correct[i, ] <- predict_all_k(pc) == catalog$metadata$category[i]
}
accuracy <- data.frame(K = seq_len(max_pcs), Accuracy = colMeans(correct))
saveRDS(list(fingerprint = catalog$fingerprint, accuracy = accuracy), loo_cache_path)
cat(sprintf("done in %.0f s · K=%d: %.1f%% · best K=%d: %.1f%%\n",
            as.numeric(difftime(Sys.time(), t0, units = "secs")), DEFAULT_K, 100 * accuracy$Accuracy[DEFAULT_K],
            which.max(accuracy$Accuracy), 100 * max(accuracy$Accuracy)))
