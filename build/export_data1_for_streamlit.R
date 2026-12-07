# Shiny Data 1이 읽는 결과(rds·음향 결과·영어 문구)를 Streamlit이 읽을 수 있게 내보낸다. 새로 계산하지 않는다.
# P3_PRISM/shiny 폴더에서 실행:  Rscript ../build/export_data1_for_streamlit.R
out <- file.path("..", "streamlit", "data1_shiny"); dir.create(out, showWarnings = FALSE)
W <- readRDS("data1/data1_firstweek.rds"); D1 <- readRDS("data1/data1_story.rds")
W$period <- as.character(W$period)
jsonlite::write_json(W, file.path(out, "firstweek.json"), digits = NA, dataframe = "columns", auto_unbox = TRUE)
jsonlite::write_json(D1$audio_counts, file.path(out, "audio_counts.json"), digits = NA, auto_unbox = TRUE)
write.csv(D1$audio, gzfile(file.path(out, "sound_map.csv.gz")), row.names = FALSE)
dir.create(file.path(out, "audio"), showWarnings = FALSE)
file.copy(list.files("data1_audio", full.names = TRUE), file.path(out, "audio"), overwrite = TRUE)
file.copy("data1_en.json", out, overwrite = TRUE)
cat("exported to", normalizePath(out), "\n")
