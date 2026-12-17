# P9 中国疫苗进入｜步骤4稳健性清单（按03_PROTOCOL §四不增不减）+ 主控补充项
# 依赖 P9_DATA / P9_OUT。主设定口径冻结：白名单24家、t=-5..+5截尾、参照-1、疫苗聚类SE
suppressMessages({ library(readxl); library(sandwich) })
raw_path <- Sys.getenv("P9_DATA"); out_dir <- Sys.getenv("P9_OUT")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

df0 <- suppressMessages(read_xlsx(raw_path, sheet = "Vaccine Purchase Data"))
df0$Year <- as.numeric(df0$Year)
df0$price <- as.numeric(df0$`Price per Dose in USD`)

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
kw <- c("sinovac","cnBG","chengdu institute","beijing institute","shanghai institute","wuhan institute",
        "changchun","chinese institute","walvax","xiamen innovax","hualan","china national biotech",
        "dalian hissen","liaoning chengda","beijing minhai","zhejiang pukang","bioKangtai","canSino",
        "anhui zhifei","north china pharmaceutical")

# 构建分析样本的通用函数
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

# 事件研究 ATT + 前趋势F（聚类SE）
run_es <- function(d, extra_fe = "") {
  f <- paste0("lnp ~ ev_f + factor(Vaccine) + factor(Year) + factor(`Procurement Mechanism`) + factor(`Income Group`)", extra_fe)
  m <- lm(as.formula(f), data = d)
  V <- vcovCL(m, cluster = d$Vaccine, type="HC1", cadjust=TRUE)
  G <- length(unique(d$Vaccine)); tc <- qt(0.975, G-1)
  co <- coef(m)
  post <- grep("^ev_f(-?[0-9]+)$", names(co), value=TRUE)
  post <- post[as.numeric(sub("ev_f","",post)) >= 0]
  L <- rep(0, length(co)); names(L) <- names(co); L[post] <- 1/length(post)
  att <- sum(L*co); se <- sqrt(as.numeric(t(L)%*%V%*%L))
  p_att <- 2*pt(-abs(att/se), G-1)
  # 前趋势
  # 注意：这里不能写成 lead <- post <- grep(...)，否则会把上面已筛好的 6 个
  # post 系数覆盖成全部 10 个 ev_f 项，导致 n_post 误报为 10（att 不受影响）。
  lead <- grep("^ev_f(-?[0-9]+)$", names(co), value=TRUE)
  lead <- lead[as.numeric(sub("ev_f","",lead)) < 0 & as.numeric(sub("ev_f","",lead)) != -1]
  if (length(lead) >= 1) {
    b <- co[lead]; Vl <- V[lead,lead,drop=FALSE]
    W <- as.numeric(t(b)%*%solve(Vl)%*%b); q <- length(lead)
    F <- W/q; pf_ <- pf(F,q,G-1,lower.tail=FALSE)
  } else { F <- NA; pf_ <- NA; q <- 0 }
  c(att=att, se=se, p_att=p_att, lo=att-tc*se, hi=att+tc*se, pct=100*(exp(att)-1),
    pre_F=F, pre_p=pf_, G=G, N=nobs(m), n_post=length(post), n_lead=q)
}

rows <- list(); errs <- list()
add <- function(name, r) rows[[length(rows)+1]] <<- data.frame(spec=name, t(r), stringsAsFactors=FALSE)
add_safe <- function(name, expr) {
  out <- tryCatch(expr, error=function(e) { errs[[length(errs)+1]] <<- data.frame(spec=name, error=conditionMessage(e), stringsAsFactors=FALSE); NULL })
  if (!is.null(out)) rows[[length(rows)+1]] <<- data.frame(spec=name, t(out), stringsAsFactors=FALSE)
}

# ---- 主口径基准（复现） ----
d <- make_sample(df0, wl24, TRUE, 5)
add_safe("00_MAIN_baseline_wl24", run_es(d))

# ---- §4 清单逐条 ----
# 1 仅WHO PQ=Yes
d1 <- make_sample(df0[toupper(as.character(df0$`WHO PQ`))=="YES", ], wl24, TRUE, 5)
add_safe("01_WHO_PQ_Yes", run_es(d1))
# 2 仅 UNICEF SD / PAHO RF 渠道
mech_ok <- grepl("UNICEF|PAHO", df0$`Procurement Mechanism`, ignore.case=TRUE)
d2 <- make_sample(df0[mech_ok, ], wl24, TRUE, 5)
add_safe("02_UNICEF_SD_PAHU_RF", run_es(d2))
# 3 剔除 COVID-19
d3 <- make_sample(df0[!grepl("COVID", df0$Vaccine, ignore.case=TRUE), ], wl24, TRUE, 5)
add_safe("03_exclude_COVID19", run_es(d3))
# 4 收入组分层（层内 Income Group 为单水平，去掉收入组FE避免collinear）
run_es_nogroup <- function(d) {
  f <- lnp ~ ev_f + factor(Vaccine) + factor(Year) + factor(`Procurement Mechanism`)
  m <- lm(as.formula(f), data=d)
  V <- vcovCL(m, cluster=d$Vaccine, type="HC1", cadjust=TRUE)
  G <- length(unique(d$Vaccine)); tc <- qt(0.975,G-1); co <- coef(m)
  post <- grep("^ev_f", names(co), value=TRUE); post <- post[as.numeric(sub("ev_f","",post))>=0]
  L <- rep(0,length(co)); names(L)<-names(co); L[post]<-1/length(post)
  att<-sum(L*co); se<-sqrt(as.numeric(t(L)%*%V%*%L)); p<-2*pt(-abs(att/se),G-1)
  lead<-grep("^ev_f",names(co),value=TRUE); lead<-lead[as.numeric(sub("ev_f","",lead))<0 & as.numeric(sub("ev_f","",lead))!=-1]
  b<-co[lead]; W<-as.numeric(t(b)%*%solve(V[lead,lead,drop=FALSE])%*%b); q<-length(lead)
  c(att=att,se=se,p_att=p,lo=att-tc*se,hi=att+tc*se,pct=100*(exp(att)-1),
    pre_F=W/q,pre_p=pf(W/q,q,G-1,lower.tail=FALSE),G=G,N=nobs(m),n_post=length(post),n_lead=q)
}
for (ig in c("LIC","LMIC","UMIC","HIC")) {
  di <- make_sample(df0[df0$`Income Group`==ig, ], wl24, TRUE, 5)
  if (nrow(di) > 50) add_safe(paste0("04_income_",ig,"_noIncomeFE"), run_es_nogroup(di))
}
# 5 winsorize 1%/99%
# 先在分析口径（正价记录）内计算分位点，避免把 0 价记录洗成正值后带入样本
d5 <- df0[!is.na(df0$price) & df0$price > 0, ]
q <- quantile(d5$price, c(0.01,0.99), na.rm=TRUE)
d5$price <- pmin(pmax(d5$price, q[1]), q[2])
add_safe("05_winsorize_1_99", run_es(make_sample(d5, wl24, TRUE, 5)))
# 6 控制 Presentation / Dosage Number / INCOTerm
d6 <- make_sample(df0, wl24, TRUE, 5)
add_safe("06_add_Presentation_Dosage_INCOTerm",
    run_es(d6, extra_fe = " + factor(`Presentation`) + factor(`Dosage Number`) + factor(`INCOTerm`)"))
# 7 关键词22家敏感性附跑（非主口径）—— 用最小FE规格避免子样本共线
run_es_minfe <- function(d) {
  f <- lnp ~ ev_f + factor(Vaccine) + factor(Year)
  m <- lm(f, data=d)
  V <- vcovCL(m, cluster=d$Vaccine, type="HC1", cadjust=TRUE)
  G <- length(unique(d$Vaccine)); tc <- qt(0.975,G-1); co <- coef(m)
  post <- grep("^ev_f", names(co), value=TRUE); post <- post[as.numeric(sub("ev_f","",post))>=0]
  L <- rep(0,length(co)); names(L)<-names(co); L[post]<-1/length(post)
  att<-sum(L*co); se<-sqrt(as.numeric(t(L)%*%V%*%L)); p<-2*pt(-abs(att/se),G-1)
  lead<-grep("^ev_f",names(co),value=TRUE); lead<-lead[as.numeric(sub("ev_f","",lead))<0 & as.numeric(sub("ev_f","",lead))!=-1]
  b<-co[lead]; W<-as.numeric(t(b)%*%solve(V[lead,lead,drop=FALSE])%*%b); q<-length(lead)
  c(att=att,se=se,p_att=p,lo=att-tc*se,hi=att+tc*se,pct=100*(exp(att)-1),
    pre_F=W/q,pre_p=pf(W/q,q,G-1,lower.tail=FALSE),G=G,N=nobs(m),n_post=length(post),n_lead=q)
}
add_safe("07_sensitivity_kw22_minfe", run_es_minfe(make_sample(df0, kw, TRUE, 5)))

# ---- 主控补充：不截尾 / 只到+3 / 前趋势敏感性 ----
add_safe("08_no_truncation_full_t", run_es(make_sample(df0, wl24, FALSE, 5)))
add_safe("09_cap_at_plus3", run_es(make_sample(df0, wl24, TRUE, 3)))
# 前趋势敏感性：参照期换 t=0（仅 lead=-5..-1 相对0），用自定义脚本
d10base <- make_sample(df0, wl24, TRUE, 5)
d10 <- d10base; d10$ev_f <- relevel(factor(d10$ev), ref="0")
add_safe("10_ref_change_to_t0", run_es(d10))
# 只取 lead=-3..-2 的前趋势敏感性：在基准上只用 lead -3,-2 做F
d11 <- d10base
f11 <- lnp ~ ev_f + factor(Vaccine)+factor(Year)+factor(`Procurement Mechanism`)+factor(`Income Group`)
m11 <- lm(f11, data=d11); V11 <- vcovCL(m11, cluster=d11$Vaccine, type="HC1", cadjust=TRUE)
co11 <- coef(m11); lead11 <- c("ev_f-3","ev_f-2")
b11 <- co11[lead11]; W11 <- as.numeric(t(b11)%*%solve(V11[lead11,lead11])%*%b11); q11 <- 2
r11 <- run_es(d11); r11["pre_F"] <- W11/q11; r11["pre_p"] <- pf(W11/q11,q11,length(unique(d11$Vaccine))-1,lower.tail=FALSE)
add_safe("11_pretrend_only_lead_m3_m2", r11)

rob <- do.call(rbind, rows)
rownames(rob) <- NULL
write.csv(rob, file.path(out_dir,"robustness_all.csv"), row.names=FALSE, fileEncoding="UTF-8")
if (length(errs)) {
  errdf <- do.call(rbind, errs); rownames(errdf) <- NULL
  write.csv(errdf, file.path(out_dir,"robustness_failed_specs.csv"), row.names=FALSE, fileEncoding="UTF-8")
  cat("=== FAILED SPECS ===\n"); print(errdf, row.names=FALSE)
}
cat("=== ROBUSTNESS SUMMARY ===\n")
print(rob[, c("spec","att","pct","p_att","pre_p","N")], row.names=FALSE, digits=4)
cat("\nDONE\n")
