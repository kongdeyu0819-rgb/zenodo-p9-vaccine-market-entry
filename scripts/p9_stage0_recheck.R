# P9 中国疫苗进入｜阶段零复核：中国厂商记录数 / 疫苗内价差 / 粗DID共线
# 只读原始数据；所有结果落到 P9_OUT（ASCII 路径），再搬运到项目 results/
suppressMessages({
  library(readxl)
})
raw_path <- Sys.getenv("P9_DATA")
out_dir  <- Sys.getenv("P9_OUT")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

df <- read_xlsx(raw_path, sheet = "Vaccine Purchase Data")
df$price <- as.numeric(df$`Price per Dose in USD`)
df <- df[!is.na(df$price) & df$price > 0, ]
df$lnp <- log(df$price)

# ---------- 1. 主控初版关键词词典（大小写不敏感） ----------
kw <- c("sinovac", "cnBG", "chengdu institute", "beijing institute",
        "shanghai institute", "wuhan institute", "changchun", "chinese institute",
        "walvax", "xiamen innovax", "hualan", "china national biotech",
        "dalian hissen", "liaoning chengda", "beijing minhai", "zhejiang pukang",
        "bioKangtai", "canSino", "anhui zhifei", "north china pharmaceutical")
pat <- paste(kw, collapse = "|")
df$china_kw <- grepl(pat, df$Manufacturer, ignore.case = TRUE)

kw_records <- sum(df$china_kw)
kw_vaccines <- length(unique(df$Vaccine[df$china_kw]))
kw_mfrs <- sort(unique(df$Manufacturer[df$china_kw]))
cat("=== KEYWORD MATCH ===\n")
cat("N china records:", kw_records, " N vaccines:", kw_vaccines,
    " N manufacturers matched:", length(kw_mfrs), "\n")
print(data.frame(Manufacturer = kw_mfrs,
                 n = sapply(kw_mfrs, function(m) sum(df$Manufacturer == m)),
                 row.names = NULL))
write.csv(data.frame(Manufacturer = kw_mfrs,
                     n = as.integer(sapply(kw_mfrs, function(m) sum(df$Manufacturer == m))),
                     row.names = NULL),
          file.path(out_dir, "recheck_kw_matched_manufacturers.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 2. 人工白名单（阶段零审定，逐条核对130厂商） ----------
whitelist <- c(
  "Sinovac Biotech Co. Ltd",
  "Beijing Institute of Biological Products Co., Ltd. (CNBG Subsidiary)",
  "Chengdu Institute of Biological Products Co.,Ltd",
  "Wuhan Institute of Biological Products Co.,Ltd (CNBG Subsidiary)",
  "Chinese Institute of Medical Biology",
  "Walvax",
  "China National Biotech Group",
  "Shanghai Institute of Biological Products Co.,Ltd (CNBG Subsidiary)",
  "CanSino Biologicals",
  "Changchun Keygen Biological Products Co.,Ltd (CNBG Subsidiary)",
  "BioKangtai",
  "Dalian Hissen",
  "Xiamen Innovax Biotech Co. Ltd.",
  "Changsheng Bio-Technology",
  "Lanzhou Institute of Biological Products Co.,Ltd (CNBG Subsidiary)",
  "Zhejiang Pukang Biology",
  "Beijing Minhai Biotec Group",
  "Hualan Biological Bacterin Co., Ltd",
  "Changchun Institute of Biological Products Co. Ltd. (CNBG Subsidiary)",
  "Chengdu Kanghua",
  "Liaoning Chengda Biotechnology",
  "North China Pharmaceutical Group",
  "China National Biotech Group Tiantan",
  "Anhui Zhifei Longcom Biopharmaceutical"
)
# 用精确匹配（大小写不敏感）避免模糊误伤
df$china_wl <- toupper(trimws(df$Manufacturer)) %in% toupper(whitelist)
wl_records <- sum(df$china_wl)
wl_vaccines <- length(unique(df$Vaccine[df$china_wl]))
cat("\n=== CURATED WHITELIST ===\n")
cat("N china records:", wl_records, " N vaccines:", wl_vaccines, "\n")
wl_tab <- data.frame(Manufacturer = whitelist,
                     n = as.integer(sapply(whitelist, function(m) sum(df$Manufacturer == m))),
                     row.names = NULL)
print(wl_tab)
write.csv(wl_tab, file.path(out_dir, "recheck_whitelist_records.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# 白名单未覆盖但关键词命中的厂商（提示差异）
cat("\n=== IN KW BUT NOT IN WHITELIST ===\n")
print(setdiff(kw_mfrs, whitelist))
cat("\n=== IN WHITELIST BUT NOT IN KW-MATCH (name not present in data) ===\n")
print(setdiff(whitelist, unique(df$Manufacturer)))

# ---------- 3. 疫苗内价差（预检1 复现） ----------
# 样本：有中国厂商（关键词口径）供货的疫苗；控制疫苗/年份/渠道/收入组 FE；OLS
vid_kw <- unique(df$Vaccine[df$china_kw])
sub <- df[df$Vaccine %in% vid_kw, ]
m1 <- lm(lnp ~ china_kw + factor(Vaccine) + factor(Year) +
           factor(`Procurement Mechanism`) + factor(`Income Group`), data = sub)
ct <- summary(m1)$coefficients["china_kwTRUE", ]
cat("\n=== WITHIN-VACCINE PRICE GAP (kw definition) ===\n")
cat("N:", nobs(m1), " N vaccines:", length(vid_kw), " N china records:", sum(sub$china_kw), "\n")
cat("coef:", ct[1], " SE:", ct[2], " t:", ct[3], " p:", ct[4], "\n")
cat("pct effect:", 100*(exp(ct[1]) - 1), "%\n")
write.csv(data.frame(term = rownames(summary(m1)$coefficients), summary(m1)$coefficients,
                     row.names = NULL),
          file.path(out_dir, "recheck_within_vaccine_gap.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# 用白名单口径再跑一次
vid_wl <- unique(df$Vaccine[df$china_wl])
sub2 <- df[df$Vaccine %in% vid_wl, ]
m1b <- lm(lnp ~ china_wl + factor(Vaccine) + factor(Year) +
            factor(`Procurement Mechanism`) + factor(`Income Group`), data = sub2)
ctb <- summary(m1b)$coefficients["china_wlTRUE", ]
cat("\n=== WITHIN-VACCINE PRICE GAP (whitelist definition) ===\n")
cat("N:", nobs(m1b), " N vaccines:", length(vid_wl), " N china records:", sum(sub2$china_wl), "\n")
cat("coef:", ctb[1], " SE:", ctb[2], " p:", ctb[4], "\n")
cat("pct effect:", 100*(exp(ctb[1]) - 1), "%\n")
write.csv(data.frame(term = rownames(summary(m1b)$coefficients), summary(m1b)$coefficients,
                     row.names = NULL),
          file.path(out_dir, "recheck_within_vaccine_gap_whitelist.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 4. 粗二分 DID（预检2 复现，验证共线爆表） ----------
entry <- tapply(df$Year[df$china_wl], df$Vaccine[df$china_wl], min)
df$has_china <- df$Vaccine %in% names(entry)
df$entry_year <- ifelse(df$Vaccine %in% names(entry), entry[df$Vaccine], NA)
df$post <- as.numeric(!is.na(df$entry_year) & df$Year >= df$entry_year)
df$treat <- as.numeric(df$has_china)
m2 <- lm(lnp ~ treat * post + factor(Vaccine) + factor(Year), data = df)
c2 <- summary(m2)$coefficients["treat:post", ]
cat("\n=== CRUDE BINARY DID (expect collinearity / blow-up) ===\n")
cat("N:", nobs(m2), "\n")
cat("treat:post coef:", c2[1], " SE:", c2[2], " t:", c2[3], " p:", c2[4], "\n")
cat("rank check: model df =", df.residual(m2), "\n")
write.csv(data.frame(term = rownames(summary(m2)$coefficients), summary(m2)$coefficients,
                     row.names = NULL),
          file.path(out_dir, "recheck_crude_did.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

cat("\nDONE. Out dir:", out_dir, "\n")
