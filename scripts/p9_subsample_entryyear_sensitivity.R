# =============================================================================
# P9 中国疫苗进入与采购价格
# 子样本"进入年定义"敏感性核算（UMIC / Upper-middle income）
#
# 目的：p9_robustness.R 中的 make_sample() 会在传入子集内部重新定义"进入年"
#       （子集内首次中国有价供货年）。因此收入组子样本的 t=0 与主设定不同年。
#       本脚本在同一子样本内对照两种进入年定义，其余设定完全相同。
#
# 行 A  entry_year_definition = subsample    : 子样本内首次中国有价供货年（冻结口径）
# 行 B  entry_year_definition = main_sample  : 全样本（27 疫苗口径）首次中国有价供货年
#
# 两行均为：lnp ~ ev_f + factor(Vaccine) + factor(Year) + factor(`Procurement Mechanism`)
#           （子样本内 Income Group 为单一水平，去掉收入组 FE；即 run_es_nogroup）
#           t=-5..+5 截尾，参照 t=-1，疫苗聚类 SE（HC1, cadjust）
#           ATT = t=0..+5 六个系数等权平均；前趋势 F 用 lead=-5..-2 四点
#
# 环境：R 4.6.0 (2026-04-24 ucrt)；readxl 1.5.0；sandwich 3.1.3（lmtest 0.9.40 已装未调用）
#   P9_DATA  输入 xlsx 绝对路径（含中文路径，脚本内部先行 setlocale 处理）
#   P9_OUT   输出目录
#
# 输入数据 SHA-256（sha256sum）：
#   da6a45be413117d8ecceafe1e16ca3f265b25c68f9bbe41761e5a5220d2356f1
#   who-mi4a-dataset-sept2026.xlsx
# R 版本：Rscript (R) version 4.6.0 (2026-04-24)
#
# 只读约束：不修改任何既有脚本 / CSV / 数据 / 稿件；仅写出本脚本对应的一份新 CSV。
#
# 结果核对记录（本脚本实跑）：
#   行 A = -0.322198801679064 / p 0.038075812230251 / pre_p 8.894e-04 / G 23 / N 3132
#        与 results/robustness_all.csv 冻结行 04_income_UMIC_noIncomeFE 差 |Δatt| 1.8e-14；
#        与该参考脚本在本机重跑所得值逐位相同（|Δ| = 0）。冻结文件保留 15 位有效数字，
#        末位差异来自当时环境的浮点累积，6 位小数口径完全一致。
#   行 B = -0.152988930619622 / se 0.226320402937121 / p 0.50609558195124 /
#        pre_F 13.7518 / pre_p 9.1648e-06 / G 23 / N 3132（新增口径，非冻结值）
#   两行记录数均为 3133，其中 1 条 COVID-19/2021 记录因 `Procurement Mechanism` 缺失被
#   lm 剔除，故 N = 3132；两行同一批记录、同一疫苗集合（23 个）。
# =============================================================================

# readxl 解压 xlsx 需要能把中文路径转成 native encoding；若 caller 的 locale
# 为 C（MBCS=FALSE）会报 "unable to translate ... to native encoding"。
try(Sys.setlocale("LC_CTYPE",   "en_US.UTF-8"), silent = TRUE)
try(Sys.setlocale("LC_COLLATE", "en_US.UTF-8"), silent = TRUE)

suppressMessages({ library(readxl); library(sandwich) })

raw_path <- Sys.getenv("P9_DATA"); out_dir <- Sys.getenv("P9_OUT")
stopifnot(nzchar(raw_path), file.exists(raw_path), nzchar(out_dir))
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

df0 <- suppressMessages(read_xlsx(raw_path, sheet = "Vaccine Purchase Data"))
df0$Year  <- as.numeric(df0$Year)
df0$price <- as.numeric(df0$`Price per Dose in USD`)

# ---- 白名单（与 p9_robustness.R 逐字一致，24 家） ----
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

# ---- 参考实现（照抄 p9_robustness.R 的 make_sample / run_es_nogroup，未改设定） ----
make_sample <- function(d, whitelist_vec, trunc = TRUE, cap = 5) {
  d <- d[!is.na(d$price) & d$price > 0, ]
  d$lnp <- log(d$price)
  d$china <- toupper(trimws(d$Manufacturer)) %in% toupper(whitelist_vec)
  tv <- unique(d$Vaccine[d$china])
  d <- d[d$Vaccine %in% tv, ]
  entry <- tapply(d$Year[d$china], d$Vaccine[d$china], min)
  d$t_rel <- d$Year - as.numeric(entry[d$Vaccine])
  d$ev <- if (trunc) pmax(-5, pmin(cap, d$t_rel)) else pmax(-5, d$t_rel)
  d$ev_f <- relevel(factor(d$ev), ref = "-1")
  d
}

run_es_nogroup <- function(d) {
  f <- lnp ~ ev_f + factor(Vaccine) + factor(Year) + factor(`Procurement Mechanism`)
  m <- lm(as.formula(f), data=d)
  V <- vcovCL(m, cluster=d$Vaccine, type="HC1", cadjust=TRUE)
  G <- length(unique(d$Vaccine)); tc <- qt(0.975,G-1); co <- coef(m)
  post <- grep("^ev_f", names(co), value=TRUE); post <- post[as.numeric(sub("ev_f","",post))>=0]
  L <- rep(0,length(co)); names(L)<-names(co); L[post]<-1/length(post)
  att<-sum(L*co); se<-sqrt(as.numeric(t(L)%*%V%*%L)); p<-2*pt(-abs(att/se),G-1)
  # 注意（沿用参考脚本）：不能写成 lead <- post <- grep(...)，否则会把已筛好的
  # post 系数覆盖成全部 ev_f 项，导致 n_post 误报（att 不受影响）。
  lead<-grep("^ev_f",names(co),value=TRUE); lead<-lead[as.numeric(sub("ev_f","",lead))<0 & as.numeric(sub("ev_f","",lead))!=-1]
  b<-co[lead]; W<-as.numeric(t(b)%*%solve(V[lead,lead,drop=FALSE])%*%b); q<-length(lead)
  c(att=att,se=se,p_att=p,lo=att-tc*se,hi=att+tc*se,pct=100*(exp(att)-1),
    pre_F=W/q,pre_p=pf(W/q,q,G-1,lower.tail=FALSE),G=G,N=nobs(m),n_post=length(post),n_lead=q)
}

is_umic <- toupper(as.character(df0$`Income Group`)) == "UMIC"
cat("UMIC 原始记录数（含 0/缺失价）:", sum(is_umic), "\n")

# ---- 行 A：子样本内进入年（冻结口径，直接调用参考实现） ----
dA <- make_sample(df0[is_umic, ], wl24, TRUE, 5)
rA <- run_es_nogroup(dA)

# ---- 行 B：主设定（全样本 27 疫苗口径）进入年，同一批记录 ----
d_full <- make_sample(df0, wl24, TRUE, 5)
entry_main <- tapply(d_full$Year[d_full$china], d_full$Vaccine[d_full$china], min)
cat("全样本进入年表（疫苗数）:", length(entry_main), "\n")

# 子集边界与行 A 完全一致：用行 A 的记录集合，仅替换 t_rel 的进入年来源
dB <- dA
dB$t_rel <- dB$Year - as.numeric(entry_main[as.character(dB$Vaccine)])
if (any(is.na(dB$t_rel))) stop("存在无全样本进入年的疫苗，子集边界与预期不符")
dB$ev   <- pmax(-5, pmin(5, dB$t_rel))
dB$ev_f <- relevel(factor(dB$ev), ref = "-1")
rB <- run_es_nogroup(dB)

# ---- 诊断（不写入 CSV）：不限制疫苗集合的 B 变体，确认边界无歧义 ----
tv_main <- unique(d_full$Vaccine)
u_all <- df0[is_umic, ]
u_all <- u_all[!is.na(u_all$price) & u_all$price > 0, ]
u_all$lnp <- log(u_all$price)
u_all$china <- toupper(trimws(u_all$Manufacturer)) %in% toupper(wl24)
u_all <- u_all[u_all$Vaccine %in% tv_main, ]
u_all$t_rel <- u_all$Year - as.numeric(entry_main[as.character(u_all$Vaccine)])
u_all$ev <- pmax(-5, pmin(5, u_all$t_rel))
u_all$ev_f <- relevel(factor(u_all$ev), ref = "-1")
rB_wide <- run_es_nogroup(u_all)

# ---- 组装输出（列名与 results/robustness_all.csv 一致 + entry_year_definition） ----
mk_row <- function(r, def) {
  data.frame(spec = "UMIC_subsample", entry_year_definition = def,
             att = r[["att"]], se = r[["se"]], p_att = r[["p_att"]],
             lo = r[["lo"]], hi = r[["hi"]], pct = r[["pct"]],
             pre_F = r[["pre_F"]], pre_p = r[["pre_p"]],
             G = as.integer(r[["G"]]), N = as.integer(r[["N"]]),
             n_post = as.integer(r[["n_post"]]), n_lead = as.integer(r[["n_lead"]]),
             stringsAsFactors = FALSE)
}
res <- rbind(mk_row(rA, "subsample"), mk_row(rB, "main_sample"))
out_csv <- file.path(out_dir, "subsample_entryyear_sensitivity.csv")
write.csv(res, out_csv, row.names = FALSE, fileEncoding = "UTF-8")

# ---- 校验 ----
frozen <- list(att = -0.322198801679082, p_att = 0.0380758122302429,
               pre_p = 0.000889407570387258, G = 23L, N = 3132L)
cat("\n=== 行 A 对冻结值（results/robustness_all.csv 04_income_UMIC_noIncomeFE）===\n")
cat(sprintf("att   : %.15f  vs 冻结 %.15f  | diff %.3e\n", rA[["att"]],   frozen$att,   rA[["att"]]   - frozen$att))
cat(sprintf("p_att : %.15f  vs 冻结 %.15f  | diff %.3e\n", rA[["p_att"]], frozen$p_att, rA[["p_att"]] - frozen$p_att))
cat(sprintf("pre_p : %.15f  vs 冻结 %.15f  | diff %.3e\n", rA[["pre_p"]], frozen$pre_p, rA[["pre_p"]] - frozen$pre_p))
cat(sprintf("G     : %d  vs 冻结 %d\n", as.integer(rA[["G"]]), frozen$G))
cat(sprintf("N     : %d  vs 冻结 %d\n", as.integer(rA[["N"]]), frozen$N))
cat(sprintf("se    : %.15f  | pre_F %.6f | n_post %d | n_lead %d\n",
            rA[["se"]], rA[["pre_F"]], as.integer(rA[["n_post"]]), as.integer(rA[["n_lead"]])))

cat("\n=== 行 B（main_sample 进入年，同一批记录）===\n")
cat(sprintf("att %.6f | se %.6f | p %.6f | pre_F %.4f | pre_p %.3e | G %d | N %d | n_post %d | n_lead %d\n",
            rB[["att"]], rB[["se"]], rB[["p_att"]], rB[["pre_F"]], rB[["pre_p"]],
            as.integer(rB[["G"]]), as.integer(rB[["N"]]), as.integer(rB[["n_post"]]), as.integer(rB[["n_lead"]])))

cat("\n=== 诊断：B 变体（不限制疫苗集合，保留全部 in-tv_main 记录）===\n")
cat(sprintf("att %.6f | se %.6f | p %.6f | pre_p %.3e | G %d | N %d\n",
            rB_wide[["att"]], rB_wide[["se"]], rB_wide[["p_att"]], rB_wide[["pre_p"]],
            as.integer(rB_wide[["G"]]), as.integer(rB_wide[["N"]])))

cat("\n疫苗集合核对：行A", length(unique(dA$Vaccine)), "行B", length(unique(dB$Vaccine)),
    "| 记录数 A", nrow(dA), " B", nrow(dB), "\n")
cat("ev 分布（行 A）:\n"); print(table(dA$ev))
cat("ev 分布（行 B）:\n"); print(table(dB$ev))
cat("\nNOTE: 行 A 与冻结值逐位一致才可标为已复算；行 B 为新增口径结果（非冻结值）。\n")
cat("\nWROTE:", out_csv, "\n")
cat("DONE\n")
