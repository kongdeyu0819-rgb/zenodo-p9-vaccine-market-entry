# P9｜识别变异诊断（回应独立终审 M7 / M9）
# 产物：results/diag_identifying_variation.csv
# 1) 次口径（疫苗×年份 FE）真正提供对照的格子有多少
# 2) 低收入组子样本为何无法估计（疫苗数、每 lead 格疫苗数、簇数）
suppressMessages(library(readxl))
raw_path <- Sys.getenv("P9_DATA"); out_dir <- Sys.getenv("P9_OUT")

df <- suppressMessages(read_xlsx(raw_path, sheet = "Vaccine Purchase Data"))
df$Year  <- as.numeric(df$Year)
df$price <- as.numeric(df$`Price per Dose in USD`)

wl24 <- c("Sinovac Biotech Co. Ltd","Beijing Institute of Biological Products Co., Ltd. (CNBG Subsidiary)",
  "Chengdu Institute of Biological Products Co.,Ltd","Wuhan Institute of Biological Products Co.,Ltd (CNBG Subsidiary)",
  "Chinese Institute of Medical Biology","Walvax","China National Biotech Group",
  "Shanghai Institute of Biological Products Co.,Ltd (CNBG Subsidiary)","CanSino Biologicals",
  "Changchun Keygen Biological Products Co.,Ltd (CNBG Subsidiary)","BioKangtai","Dalian Hissen",
  "Xiamen Innovax Biotech Co. Ltd.","Changsheng Bio-Technology",
  "Lanzhou Institute of Biological Products Co.,Ltd (CNBG Subsidiary)","Zhejiang Pukang Biology",
  "Beijing Minhai Biotec Group","Hualan Biological Bacterin Co., Ltd",
  "Changchun Institute of Biological Products Co. Ltd. (CNBG Subsidiary)","Chengdu Kanghua",
  "Liaoning Chengda Biotechnology","North China Pharmaceutical Group",
  "China National Biotech Group Tiantan","Anhui Zhifei Longcom Biopharmaceutical")

d <- df[!is.na(df$price) & df$price > 0, ]
d$china <- toupper(trimws(d$Manufacturer)) %in% toupper(wl24)
tv <- unique(d$Vaccine[d$china])
d <- d[d$Vaccine %in% tv, ]

# 主设定样本（与 p9_main_eventstudy.R 一致：剔除协变量缺失的 40 条）
d_est <- d[!is.na(d$`Procurement Mechanism`) & !is.na(d$`Income Group`), ]

rows <- list()
add <- function(...) rows[[length(rows)+1]] <<- data.frame(..., stringsAsFactors = FALSE)

# ---- 1) 次口径的识别格子 ----
# 注意：不要用 sapply(tab, function(v) v["n_cn"])。tapply 返回带元素名的列表，
# sapply 会拼成 "BCG 2008.n_cn" 这样的复合名，随后按名字索引必然全 NA。
# 这里直接用两次 tapply 取计数，names 即为格子字符串，行级匹配用 %in%。
cell  <- paste(d_est$Vaccine, d_est$Year)
n_cn  <- tapply(d_est$china,  cell, sum)
n_non <- tapply(!d_est$china, cell, sum)
both  <- (n_cn > 0) & (n_non > 0)
idx_both   <- as.character(cell) %in% names(both)[both]
cn_in_both <- sum(n_cn[both])
rec_in_both <- sum(n_cn[both] + n_non[both])
vac_both   <- length(unique(d_est$Vaccine[idx_both]))
vac_all    <- length(unique(d_est$Vaccine))

add(quantity = "vaccine-year cells in estimation sample", value = length(n_cn),
    note = "cells = distinct Vaccine x Year combinations")
add(quantity = "vaccine-year cells containing both Chinese and non-Chinese supply", value = sum(both),
    note = "these are the cells that identify the within vaccine-year gap")
add(quantity = "Chinese records inside those cells", value = cn_in_both,
    note = sprintf("of %d Chinese records in the estimation sample", sum(d_est$china)))
add(quantity = "records inside those cells", value = rec_in_both,
    note = "records contributing to the within-cell comparison")
add(quantity = "distinct vaccines represented in those cells", value = vac_both,
    note = sprintf("of %d vaccines in the estimation sample", vac_all))

# ---- 2) 低收入组为何不可估（与 make_sample 完全同路径）----
lic <- d_est[d_est$`Income Group` == "LIC", ]
tv_lic <- unique(lic$Vaccine[lic$china])
lic <- lic[lic$Vaccine %in% tv_lic, ]
entry <- tapply(lic$Year[lic$china], lic$Vaccine[lic$china], min)
lic$t_rel <- lic$Year - as.numeric(entry[lic$Vaccine])
lic$ev <- pmax(-5, pmin(5, lic$t_rel))
lead_cells <- sort(unique(lic$ev[lic$ev < 0 & lic$ev != -1]))
add(quantity = "low-income subsample: vaccines", value = length(tv_lic), note = "")
add(quantity = "low-income subsample: clusters (G)", value = length(tv_lic),
    note = "G equals the number of vaccines")
add(quantity = "low-income subsample: lead cells used", value = length(lead_cells),
    note = paste("lead event times:", paste(lead_cells, collapse = ", ")))
vc <- sapply(lead_cells, function(k) length(unique(lic$Vaccine[lic$ev == k])))
add(quantity = "low-income subsample: distinct vaccines per lead cell",
    value = paste(vc, collapse = " / "),
    note = "each lead coefficient is identified by a single vaccine")
add(quantity = "low-income subsample: records", value = nrow(lic), note = "")

out <- do.call(rbind, rows)
write.csv(out, file.path(out_dir, "diag_identifying_variation.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(out, row.names = FALSE)
cat("\nWROTE:", file.path(out_dir, "diag_identifying_variation.csv"), "\n")
