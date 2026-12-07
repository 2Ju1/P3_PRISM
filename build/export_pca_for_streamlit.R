# Shiny가 만든 PCA 모델(shiny/cache/pca_model.rds)을 Streamlit이 읽을 수 있는 파일로 내보낸다.
# 두 앱이 같은 PCA(같은 평균·주성분·점수)와 같은 사진 전처리 결과를 쓰게 하려는 것이다.
# P3_PRISM/shiny 폴더에서 실행:  Rscript ../build/export_pca_for_streamlit.R
# 출력: ../streamlit/pca_cache/  (float64는 little-endian, 행렬은 행 우선으로 저장)
suppressMessages(library(magick))
out <- file.path("..", "streamlit", "pca_cache")
dir.create(out, showWarnings = FALSE, recursive = TRUE)
m <- readRDS(file.path("cache", "pca_model.rds"))
loo <- readRDS(file.path("cache", "catalog_loo_accuracy.rds"))

# app.R의 read_shoe()와 같은 전처리 (팀 사진·self-check 사진용)
read_shoe <- function(path) {
  img <- image_convert(image_resize(image_read(path), "64x64!"), colorspace = "gray", format = "png")
  as.numeric(t(matrix(as.integer(image_data(img, channels = "gray")), 64, 64)))
}
w64 <- function(x, name) writeBin(as.double(x), file.path(out, name), size = 8, endian = "little")

w64(m$mean, "mean.f64")
w64(t(m$rotation), "rotation.f64")        # 4096 x 100, 행 우선 (t() 후 열 우선 = 원래 행렬의 행 우선)
w64(t(m$scores), "scores.f64")            # 2000 x 100, 행 우선
w64(m$explained, "explained.f64")
writeBin(as.vector(t(m$pixels)), file.path(out, "pixels.u8"))   # 2000 x 4096
write.csv(m$metadata[, c("id", "category")], file.path(out, "metadata.csv"), row.names = FALSE)
write.csv(loo$accuracy, file.path(out, "catalog_loo_accuracy.csv"), row.names = FALSE)

photo_set <- function(dir, files, name) {
  px <- t(vapply(file.path(dir, files), read_shoe, numeric(4096)))
  writeBin(as.raw(px[, ] |> t() |> as.vector()), file.path(out, paste0(name, ".u8")))
  writeLines(files, file.path(out, paste0(name, ".txt")))
}
photo_set("our_shoes", list.files("our_shoes", "\\.(jpg|jpeg|png)$", ignore.case = TRUE), "our_shoes")
sc <- read.csv(file.path("selfcheck", "labels.csv"), stringsAsFactors = FALSE)
photo_set("selfcheck", sc$photo, "selfcheck")
write.csv(sc, file.path(out, "selfcheck_labels.csv"), row.names = FALSE)
cat("exported to", normalizePath(out), "\n")
