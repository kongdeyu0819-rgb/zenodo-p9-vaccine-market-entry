# P9 中国疫苗进入｜阶段零数据探查（只读原始数据，导出厂商清单）
suppressMessages(library(readxl))

raw_path <- Sys.getenv("P9_DATA")
out_dir  <- Sys.getenv("P9_OUT")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

df <- read_xlsx(raw_path, sheet = "Vaccine Purchase Data")
cat("DIM:", nrow(df), "x", ncol(df), "\n")
cat("COLS:\n"); print(names(df))
cat("\nYEAR RANGE:", min(df$Year, na.rm = TRUE), "-", max(df$Year, na.rm = TRUE), "\n")
cat("N vaccines:", length(unique(df$Vaccine)),
    " N manufacturers:", length(unique(df$Manufacturer)),
    " N countries:", length(unique(df$`Country alias 2026`)), "\n")

price_col <- "Price per Dose in USD"
cat("\nPRICE SUMMARY:\n")
print(summary(df[[price_col]]))
cat("N price NA:", sum(is.na(df[[price_col]])),
    " N price<=0:", sum(df[[price_col]] <= 0, na.rm = TRUE), "\n")

# 厂商清单：记录数、疫苗数、首末年
mn <- as.data.frame(table(df$Manufacturer), stringsAsFactors = FALSE)
names(mn) <- c("Manufacturer", "n_records")
mn$n_vaccines <- as.integer(tapply(df$Vaccine, df$Manufacturer, function(x) length(unique(x)))[mn$Manufacturer])
mn$first_year <- as.integer(tapply(df$Year, df$Manufacturer, min, na.rm = TRUE)[mn$Manufacturer])
mn$last_year  <- as.integer(tapply(df$Year, df$Manufacturer, max, na.rm = TRUE)[mn$Manufacturer])
mn <- mn[order(-mn$n_records, mn$Manufacturer), ]
rownames(mn) <- NULL
write.csv(mn, file.path(out_dir, "mfg_inventory.csv"), row.names = FALSE, fileEncoding = "UTF-8")

cat("\n=== ALL MANUFACTURERS (n_records | n_vaccines | first-last | name) ===\n")
for (i in seq_len(nrow(mn))) {
  cat(sprintf("%5d | %2d | %d-%d | %s\n",
              mn$n_records[i], mn$n_vaccines[i],
              mn$first_year[i], mn$last_year[i], mn$Manufacturer[i]))
}
cat("\nWROTE:", file.path(out_dir, "mfg_inventory.csv"), "\n")
