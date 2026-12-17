# P9｜稳健性红旗诊断：PQ子样本翻转 / 收入组失败 / kw22奇异
suppressMessages({ library(readxl); library(sandwich) })
raw_path <- Sys.getenv("P9_DATA"); out_dir <- Sys.getenv("P9_OUT")
df <- suppressMessages(read_xlsx(raw_path, sheet="Vaccine Purchase Data"))
df$Year <- as.numeric(df$Year); df$price <- as.numeric(df$`Price per Dose in USD`)
df <- df[!is.na(df$price) & df$price>0, ]; df$lnp <- log(df$price)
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
df$china <- toupper(trimws(df$Manufacturer)) %in% toupper(wl24)

diag_one <- function(label, dd) {
  tv <- unique(dd$Vaccine[dd$china])
  dd <- dd[dd$Vaccine %in% tv, ]
  entry <- tapply(dd$Year[dd$china], dd$Vaccine[dd$china], min)
  dd$t_rel <- dd$Year - as.numeric(entry[dd$Vaccine])
  dd$ev <- pmax(-5, pmin(5, dd$t_rel)); dd$ev_f <- relevel(factor(dd$ev), ref="-1")
  cat("\n###", label, "###\n")
  cat("N=",nrow(dd)," vaccines=",length(tv)," china_rec=",sum(dd$china),"\n")
  cat("ev levels present:", paste(sort(unique(dd$ev)),collapse=","), "\n")
  cat("ev table:\n"); print(table(dd$ev))
  cat("n vaccines per ev:\n"); print(sapply(sort(unique(dd$ev)), function(t) length(unique(dd$Vaccine[dd$ev==t]))))
  # FE水平数
  for (v in c("Vaccine","Year","Procurement Mechanism","Income Group")) {
    nv <- length(unique(dd[[v]]))
    cat(sprintf("  FE %s levels = %d\n", v, nv))
  }
  # china by ev 交叉（识别来源）
  cat("china records by ev:\n"); print(table(dd$ev[dd$china]))
  invisible(dd)
}

d_pq <- diag_one("WHO PQ Yes", df[df$`WHO PQ`=="Yes", ])
d_lic <- diag_one("Income LIC", df[df$`Income Group`=="LIC", ])
cat("\nDONE\n")
