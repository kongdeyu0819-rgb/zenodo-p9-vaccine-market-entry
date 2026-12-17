# P9 中国疫苗进入｜主设定：事件研究 + 前趋势F + 汇总ATT + 次口径（白名单24家主口径）
# 依赖 P9_DATA / P9_OUT。冻结口径见 03_PROTOCOL_冻结区.md
suppressMessages({
  library(readxl); library(sandwich); library(lmtest)
})
raw_path <- Sys.getenv("P9_DATA")
out_dir  <- Sys.getenv("P9_OUT")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

df <- suppressMessages(read_xlsx(raw_path, sheet = "Vaccine Purchase Data"))
df$Year <- as.numeric(df$Year)
df$price <- as.numeric(df$`Price per Dose in USD`)
df <- df[!is.na(df$price) & df$price > 0, ]
df$lnp <- log(df$price)

whitelist <- c(
  "Sinovac Biotech Co. Ltd","Beijing Institute of Biological Products Co., Ltd. (CNBG Subsidiary)",
  "Chengdu Institute of Biological Products Co.,Ltd","Wuhan Institute of Biological Products Co.,Ltd (CNBG Subsidiary)",
  "Chinese Institute of Medical Biology","Walvax","China National Biotech Group",
  "Shanghai Institute of Biological Products Co.,Ltd (CNBG Subsidiary)","CanSino Biologicals",
  "Changchun Keygen Biological Products Co.,Ltd (CNBG Subsidiary)","BioKangtai","Dalian Hissen",
  "Xiamen Innovax Biotech Co. Ltd.","Changsheng Bio-Technology",
  "Lanzhou Institute of Biological Products Co.,Ltd (CNBG Subsidiary)","Zhejiang Pukang Biology",
  "Beijing Minhai Biotec Group","Hualan Biological Bacterin Co., Ltd",
  "Changchun Institute of Biological Products Co. Ltd. (CNBG Subsidiary)","Chengdu Kanghua",
  "Liaoning Chengda Biotechnology","North China Pharmaceutical Group",
  "China National Biotech Group Tiantan","Anhui Zhifei Longcom Biopharmaceutical"
)
df$china <- toupper(trimws(df$Manufacturer)) %in% toupper(whitelist)

# ===== 样本：白名单435条所在的27种疫苗的全部有价格交易 =====
treated_vac <- unique(df$Vaccine[df$china])
d <- df[df$Vaccine %in% treated_vac, ]

# 事件时点 t0 = 该疫苗首次出现白名单中国厂商供货的年份
entry <- tapply(d$Year[d$china], d$Vaccine[d$china], min)
d$t_rel <- d$Year - as.numeric(entry[d$Vaccine])
# 端点截尾到 -5..+5
d$ev <- pmax(-5, pmin(5, d$t_rel))
d$ev_f <- factor(d$ev)
d$ev_f <- relevel(d$ev_f, ref = "-1")   # 参照期 t=-1
# 各 event time 的描述（诊断）
ev_desc <- data.frame(event_time = sort(unique(d$ev)),
                      n_records = as.integer(table(d$ev)[as.character(sort(unique(d$ev)))]))
ev_desc$n_vaccines <- sapply(ev_desc$event_time, function(t) length(unique(d$Vaccine[d$ev == t])))
write.csv(ev_desc, file.path(out_dir, "main_eventtime_description.csv"), row.names=FALSE, fileEncoding="UTF-8")
cat("=== EVENT TIME DESCRIPTION ===\n"); print(ev_desc); cat("\n")

# ===== 主口径：事件研究回归 =====
f_es <- lnp ~ ev_f + factor(Vaccine) + factor(Year) +
              factor(`Procurement Mechanism`) + factor(`Income Group`)
m_es <- lm(f_es, data = d)
V_es <- vcovCL(m_es, cluster = d$Vaccine, type = "HC1", cadjust = TRUE)
G <- length(unique(d$Vaccine))
tcrit <- qt(0.975, G - 1)

es_terms <- grep("^ev_f", names(coef(m_es)), value = TRUE)
es_tab <- data.frame(
  term = es_terms,
  event_time = as.numeric(sub("ev_f", "", es_terms)),
  coef = coef(m_es)[es_terms],
  cluster_se = sqrt(diag(V_es)[es_terms]),
  stringsAsFactors = FALSE
)
es_tab$t <- es_tab$coef / es_tab$cluster_se
es_tab$p <- 2 * pt(-abs(es_tab$t), df = G - 1)
es_tab$ci_lo <- es_tab$coef - tcrit * es_tab$cluster_se
es_tab$ci_hi <- es_tab$coef + tcrit * es_tab$cluster_se
es_tab <- es_tab[order(es_tab$event_time), ]; rownames(es_tab) <- NULL
write.csv(es_tab, file.path(out_dir, "main_eventstudy_coefficients.csv"), row.names=FALSE, fileEncoding="UTF-8")
cat("=== EVENT STUDY COEFS ===\n"); print(es_tab[,c("event_time","coef","cluster_se","p")]); cat("\n")

# ===== 前趋势：全部 lead (t<0, 不含参照-1) 联合 F=0 =====
lead_idx <- which(es_tab$event_time < 0 & es_tab$event_time != -1)
lead_names <- es_tab$term[lead_idx]
b_lead <- coef(m_es)[lead_names]
V_lead <- V_es[lead_names, lead_names, drop = FALSE]
q <- length(lead_names)
W <- as.numeric(t(b_lead) %*% solve(V_lead) %*% b_lead)
Fstat <- W / q
p_pretrend <- pf(Fstat, q, G - 1, lower.tail = FALSE)
cat(sprintf("=== PRETREND F (leads %s) : F=%.4f df1=%d df2=%d p=%.4f ===\n",
            paste(lead_names, collapse=","), Fstat, q, G-1, p_pretrend))
write.csv(data.frame(test="pretrend_leads_joint_F", F=Fstat, df1=q, df2=G-1,
                     p=p_pretrend, leads=paste(lead_names, collapse=";"),
                     pass = ifelse(p_pretrend > 0.05, "PASS", "FAIL")),
          file.path(out_dir, "main_pretrend_F.csv"), row.names=FALSE, fileEncoding="UTF-8")

# ===== 汇总 ATT：post 期(t>=0) 系数线性组合的平均值（聚类SE） =====
post_idx <- which(es_tab$event_time >= 0)
post_names <- es_tab$term[post_idx]
L <- rep(0, length(coef(m_es))); names(L) <- names(coef(m_es))
L[post_names] <- 1 / length(post_names)
att <- sum(L * coef(m_es))
se_att <- sqrt(as.numeric(t(L) %*% V_es %*% L))
p_att <- 2 * pt(-abs(att/se_att), df = G - 1)
att_res <- data.frame(att = att, cluster_se = se_att, t = att/se_att, p = p_att,
                      ci_lo = att - tcrit*se_att, ci_hi = att + tcrit*se_att,
                      pct = 100*(exp(att)-1), G = G,
                      post_terms = paste(post_names, collapse=";"),
                      pass = ifelse(att < 0 & p_att < 0.05, "PASS", "FAIL"))
write.csv(att_res, file.path(out_dir, "main_att_summary.csv"), row.names=FALSE, fileEncoding="UTF-8")
cat(sprintf("=== SUMMARY ATT (post avg, cluster SE): %.4f (SE %.4f, p %.4f, %.2f%%) ===\n",
            att, se_att, p_att, 100*(exp(att)-1)))

# ===== 次口径：疫苗×年份 FE 的中国 vs 非中国价差 =====
d2 <- d
d2$vy <- paste(d2$Vaccine, d2$Year, sep=" | ")
f_sec <- lnp ~ china + factor(vy) + factor(`Procurement Mechanism`) + factor(`Income Group`)
m_sec <- lm(f_sec, data = d2)
V_sec <- vcovCL(m_sec, cluster = d2$Vaccine, type = "HC1", cadjust = TRUE)
G2 <- length(unique(d2$Vaccine)); tc2 <- qt(0.975, G2-1)
sec_name <- "chinaTRUE"
b_sec <- coef(m_sec)[sec_name]; se_sec <- sqrt(V_sec[sec_name, sec_name])
p_sec <- 2*pt(-abs(b_sec/se_sec), df=G2-1)
# china_rec 必须与 N=nobs(m_sec) 同口径：只数进入估计的观测，
# 否则会把 lm 因缺失协变量丢弃的那 1 条中国记录也算进去（435 vs N 10,653）。
used_sec  <- as.integer(rownames(model.frame(m_sec)))
china_rec <- sum(d2$china[used_sec])
sec_res <- data.frame(coef=b_sec, cluster_se=se_sec, t=b_sec/se_sec, p=p_sec,
                      ci_lo=b_sec-tc2*se_sec, ci_hi=b_sec+tc2*se_sec,
                      pct=100*(exp(b_sec)-1), N=nobs(m_sec), china_rec=china_rec, G=G2)
write.csv(sec_res, file.path(out_dir, "main_second_spec.csv"), row.names=FALSE, fileEncoding="UTF-8")
cat(sprintf("=== SECOND SPEC (vaccine-year FE): coef %.4f (SE %.4f, p %.4f, %.2f%%, N=%d) ===\n",
            b_sec, se_sec, p_sec, 100*(exp(b_sec)-1), nobs(m_sec)))

# ===== 事件研究图 =====
png(file.path(out_dir, "main_eventstudy_plot.png"), width=1100, height=700, res=130)
plot(es_tab$event_time, es_tab$coef, pch=19, cex=1.3,
     xlab="Years since first Chinese supplier entry (t=0)", ylab="Log price difference (ref = t-1)",
     main="Event study: effect of Chinese manufacturer entry on vaccine price",
     ylim=c(min(es_tab$ci_lo, -0.1), max(es_tab$ci_hi, 0.1)), xaxt="n")
axis(1, at=-5:5)
arrows(es_tab$event_time, es_tab$ci_lo, es_tab$event_time, es_tab$ci_hi,
       code=3, angle=90, length=0.05, lwd=1.2)
abline(h=0, lty=2, col="grey50")
abline(v=-0.5, lty=3, col="grey70")
# 标注参照期
ref <- es_tab[es_tab$event_time == -1, ]
if (nrow(ref) == 1) points(ref$event_time, 0, pch=1, cex=1.6, col="grey40")
legend("bottomleft", legend=c("Point estimate", "95% CI (vaccine-clustered)", "Reference t=-1"),
       pch=c(19,NA,1), lty=c(NA,1,NA), bty="n", cex=0.85)
dev.off()
cat("PLOT:", file.path(out_dir, "main_eventstudy_plot.png"), "\n")
cat("DONE\n")
