# P9 中国疫苗进入｜阶段零复核最终版：三数字 + 白名单，结果落盘
# 依赖环境变量 P9_DATA(ASCII xlsx 路径) 与 P9_OUT(ASCII 输出目录)
suppressMessages({
  library(readxl)
  library(sandwich)
  library(lmtest)
})
raw_path <- Sys.getenv("P9_DATA")
out_dir  <- Sys.getenv("P9_OUT")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

df0 <- suppressMessages(read_xlsx(raw_path, sheet = "Vaccine Purchase Data"))
df0$price <- as.numeric(df0$`Price per Dose in USD`)

res_lines <- character(0)
say <- function(...) { s <- paste0(...); cat(s, "\n"); res_lines <<- c(res_lines, s) }

# ===== 数据全貌 =====
say("=== DATA OVERVIEW ===")
say("N rows:", nrow(df0))
say("N vaccines:", length(unique(df0$Vaccine)),
    " N manufacturers:", length(unique(df0$Manufacturer)),
    " N countries:", length(unique(df0$`Country alias 2026`)))
say("Year range:", min(df0$Year, na.rm=TRUE), "-", max(df0$Year, na.rm=TRUE))
say("Price NA:", sum(is.na(df0$price)), " Price<=0:", sum(df0$price<=0, na.rm=TRUE))

# ===== 白名单 =====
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
wl_df <- data.frame(Manufacturer = whitelist, stringsAsFactors = FALSE)
wl_df$n_records_all <- sapply(wl_df$Manufacturer, function(m) sum(df0$Manufacturer == m, na.rm=TRUE))
wl_df <- wl_df[order(-wl_df$n_records_all), ]; rownames(wl_df) <- NULL
write.csv(wl_df, file.path(out_dir, "china_whitelist.csv"), row.names=FALSE, fileEncoding="UTF-8")

# 关键词口径（主控初版）复现
kw <- c("sinovac", "cnBG", "chengdu institute", "beijing institute",
        "shanghai institute", "wuhan institute", "changchun", "chinese institute",
        "walvax", "xiamen innovax", "hualan", "china national biotech",
        "dalian hissen", "liaoning chengda", "beijing minhai", "zhejiang pukang",
        "bioKangtai", "canSino", "anhui zhifei", "north china pharmaceutical")
df0$china_kw <- grepl(paste(kw, collapse="|"), df0$Manufacturer, ignore.case=TRUE)
df0$china_wl <- toupper(trimws(df0$Manufacturer)) %in% toupper(whitelist)

df0$has_price <- !is.na(df0$price) & df0$price > 0
d_price <- df0[df0$has_price, ]

say("\n=== CHECK 1: CHINA MANUFACTURER RECORDS ===")
say("KW all rows: records =", sum(df0$china_kw), " vaccines =", length(unique(df0$Vaccine[df0$china_kw])),
    " manufacturers =", length(unique(df0$Manufacturer[df0$china_kw])))
say("KW priced rows: records =", sum(d_price$china_kw), " vaccines =", length(unique(d_price$Vaccine[d_price$china_kw])))
say("WL all rows: records =", sum(df0$china_wl), " vaccines =", length(unique(df0$Vaccine[df0$china_wl])),
    " manufacturers =", length(unique(df0$Manufacturer[df0$china_wl])))
say("WL priced rows: records =", sum(d_price$china_wl), " vaccines =", length(unique(d_price$Vaccine[d_price$china_wl])))

cmp <- data.frame(
  Manufacturer = sort(unique(c(df0$Manufacturer[df0$china_kw], df0$Manufacturer[df0$china_wl]))),
  stringsAsFactors = FALSE)
cmp$in_kw <- toupper(cmp$Manufacturer) %in% toupper(unique(df0$Manufacturer[df0$china_kw]))
cmp$in_wl <- toupper(cmp$Manufacturer) %in% toupper(whitelist)
cmp$n_records_all <- sapply(cmp$Manufacturer, function(m) sum(df0$Manufacturer == m, na.rm=TRUE))
cmp$n_records_priced <- sapply(cmp$Manufacturer, function(m) sum(d_price$Manufacturer == m, na.rm=TRUE))
write.csv(cmp, file.path(out_dir, "kw_vs_whitelist_compare.csv"), row.names=FALSE, fileEncoding="UTF-8")

# ===== 分析样本 =====
df <- df0[!is.na(df0$price) & df0$price > 0, ]
df$lnp <- log(df$price)

# ===== CHECK 2: WITHIN-VACCINE GAP (KW 口径，复现预检) =====
vid_kw <- unique(df$Vaccine[df$china_kw])
sub1 <- df[df$Vaccine %in% vid_kw, ]
f1 <- lnp ~ china_kw + factor(Vaccine) + factor(Year) +
       factor(`Procurement Mechanism`) + factor(`Income Group`)
m1 <- lm(f1, data = sub1)
b1 <- coef(m1)["china_kwTRUE"]
se_ols <- sqrt(vcov(m1)["china_kwTRUE","china_kwTRUE"])
p_ols  <- 2*pt(-abs(b1/se_ols), df.residual(m1))
vc_cl  <- vcovCL(m1, cluster = sub1$Vaccine, type = "HC1", cadjust = TRUE)
se_cl  <- sqrt(vc_cl["china_kwTRUE","china_kwTRUE"])
p_cl   <- 2*pt(-abs(b1/se_cl), df = length(unique(sub1$Vaccine))-1)
say("\n=== CHECK 2: WITHIN-VACCINE PRICE GAP (KW) ===")
say("N =", nobs(m1), " vaccines =", length(vid_kw), " china records =", sum(sub1$china_kw))
say(sprintf("coef = %.6f  OLS_SE = %.6f  OLS_p = %.3g  CL_SE = %.6f  CL_p = %.4g  pct = %.2f%%",
            b1, se_ols, p_ols, se_cl, p_cl, 100*(exp(b1)-1)))
c1 <- data.frame(term=names(coef(m1)), coef=coef(m1),
                 ols_se=sqrt(diag(vcov(m1))), cluster_se=sqrt(diag(vc_cl)))
c1$ols_p <- 2*pt(-abs(c1$coef/c1$ols_se), df.residual(m1))
c1$cluster_p <- 2*pt(-abs(c1$coef/c1$cluster_se), df=length(unique(sub1$Vaccine))-1)
write.csv(c1, file.path(out_dir, "check2_within_vaccine_gap_kw.csv"), row.names=FALSE, fileEncoding="UTF-8")

# WL 口径
vid_wl <- unique(df$Vaccine[df$china_wl])
sub1b <- df[df$Vaccine %in% vid_wl, ]
f1b <- lnp ~ china_wl + factor(Vaccine) + factor(Year) +
        factor(`Procurement Mechanism`) + factor(`Income Group`)
m1b <- lm(f1b, data = sub1b)
b1b <- coef(m1b)["china_wlTRUE"]
se_ols_b <- sqrt(vcov(m1b)["china_wlTRUE","china_wlTRUE"])
vc_cl_b  <- vcovCL(m1b, cluster=sub1b$Vaccine, type="HC1", cadjust=TRUE)
se_cl_b  <- sqrt(vc_cl_b["china_wlTRUE","china_wlTRUE"])
say("\n=== CHECK 2b: WITHIN-VACCINE GAP (WHITELIST) ===")
say("N =", nobs(m1b), " vaccines =", length(vid_wl), " china records =", sum(sub1b$china_wl))
say(sprintf("coef = %.6f  OLS_SE = %.6f  CL_SE = %.6f  CL_p = %.4g  pct = %.2f%%",
            b1b, se_ols_b, se_cl_b, 2*pt(-abs(b1b/se_cl_b), df=length(unique(sub1b$Vaccine))-1),
            100*(exp(b1b)-1)))

# ===== CHECK 3: CRUDE BINARY DID 共线 =====
entry <- tapply(df$Year[df$china_wl], df$Vaccine[df$china_wl], min)
df$has_china <- as.numeric(df$Vaccine %in% names(entry))
df$post <- as.numeric(df$Vaccine %in% names(entry) & df$Year >= as.numeric(entry[df$Vaccine]))
m2 <- lm(lnp ~ has_china*post + factor(Vaccine) + factor(Year), data=df)
co2 <- coef(m2)
 aliased_terms <- names(co2)[is.na(co2)]
c3 <- data.frame(term=rownames(summary(m2)$coefficients), summary(m2)$coefficients, row.names=NULL)
write.csv(c3, file.path(out_dir, "check3_crude_did_full.csv"), row.names=FALSE, fileEncoding="UTF-8")
say("\n=== CHECK 3: CRUDE BINARY DID ===")
say("interaction coef (has_china:post) =", ifelse(is.na(co2["has_china:post"]), "NA (ALIASED/DROPPED)", co2["has_china:post"]))
say("model matrix rank =", qr(model.matrix(m2))$rank, "of", ncol(model.matrix(m2)), "columns")
say("aliased/dropped terms:", paste(aliased_terms, collapse=", "))
say("=> has_china:post perfectly collinear with vaccine FE; identification FAILS as expected")
write.csv(data.frame(diagnostic=c("interaction_coef","model_rank","model_cols","aliased_terms"),
                     value=c(ifelse(is.na(co2["has_china:post"]),"NA_DROPPED",as.character(co2["has_china:post"])),
                             as.character(qr(model.matrix(m2))$rank), as.character(ncol(model.matrix(m2))),
                             paste(aliased_terms, collapse="; "))),
          file.path(out_dir,"check3_collinearity_diagnostic.csv"), row.names=FALSE, fileEncoding="UTF-8")

# ===== 保存运行日志 =====
writeLines(res_lines, file.path(out_dir, "stage0_runlog.txt"), useBytes=TRUE)
cat("\nDONE. Output:", out_dir, "\n")
