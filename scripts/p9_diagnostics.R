# P9 中国疫苗进入｜主设定诊断补充：秩/共线、对照池、前趋势覆盖、entry分布、截尾端点
# 依赖 P9_DATA / P9_OUT
suppressMessages({ library(readxl); library(sandwich) })
raw_path <- Sys.getenv("P9_DATA"); out_dir <- Sys.getenv("P9_OUT")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
df <- suppressMessages(read_xlsx(raw_path, sheet = "Vaccine Purchase Data"))
df$Year <- as.numeric(df$Year)
df$price <- as.numeric(df$`Price per Dose in USD`)
df <- df[!is.na(df$price) & df$price > 0, ]; df$lnp <- log(df$price)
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
treated_vac <- unique(df$Vaccine[df$china])
d <- df[df$Vaccine %in% treated_vac, ]
all_vac <- unique(df$Vaccine)
entry <- tapply(d$Year[d$china], d$Vaccine[d$china], min)
d$t_rel <- d$Year - as.numeric(entry[d$Vaccine])
d$ev <- pmax(-5, pmin(5, d$t_rel))
d$ev_f <- relevel(factor(d$ev), ref = "-1")

# ---- 1. entry 年份分布 ----
ey <- sort(as.numeric(entry))
entry_tab <- data.frame(entry_year = sort(unique(ey)),
                        n_vaccines = as.integer(table(ey)[as.character(sort(unique(ey)))]))
# n_china_records_that_year 指的是该日历年内白名单中国厂商供应的记录条数，
# 不是"本年新进入疫苗的记录数"；列名点明这一点，避免被误读。
entry_tab$n_china_records_that_year <- sapply(entry_tab$entry_year, function(y) sum(d$china & d$Year == y))
write.csv(entry_tab, file.path(out_dir,"diag_entry_year_distribution.csv"), row.names=FALSE, fileEncoding="UTF-8")
cat("=== ENTRY YEAR DISTRIBUTION ===\n"); print(entry_tab); cat("\n")

# ---- 2. 对照池说明 ----
pool <- data.frame(
  item = c("vaccines_in_raw","vaccines_with_china_priced","vaccines_never_treated",
           "treated_vaccines_in_sample","identification_source"),
  value = c(length(all_vac), length(treated_vac), length(setdiff(all_vac, treated_vac)),
            length(treated_vac), "not-yet-treated vaccines at each t (staggered entry); NO never-treated control")
)
write.csv(pool, file.path(out_dir,"diag_control_pool.csv"), row.names=FALSE, fileEncoding="UTF-8")
cat("=== CONTROL POOL ===\n"); print(pool); cat("\n")

# ---- 3. 主设定模型矩阵的秩与 aliased/drop 项 ----
f_es <- lnp ~ ev_f + factor(Vaccine) + factor(Year) +
              factor(`Procurement Mechanism`) + factor(`Income Group`)
m_es <- lm(f_es, data = d)
X <- model.matrix(m_es)
qrX <- qr(X)
co <- coef(m_es)
aliased <- names(co)[is.na(co)]
diag_rank <- data.frame(
  n_rows = nrow(X), n_cols = ncol(X), matrix_rank = qrX$rank,
  rank_deficient_by = ncol(X) - qrX$rank,
  n_aliased_coefs = length(aliased),
  aliased_terms = if (length(aliased)) paste(aliased, collapse="; ") else "NONE",
  ev_f_any_aliased = any(grepl("^ev_f", aliased)),
  stringsAsFactors = FALSE
)
write.csv(diag_rank, file.path(out_dir,"diag_model_rank_aliased.csv"), row.names=FALSE, fileEncoding="UTF-8")
cat("=== MODEL RANK ===\n"); print(diag_rank); cat("\n")

# ---- 4. 前趋势检验实际覆盖疫苗数（按 lead 格） ----
lead_desc <- data.frame(
  event_time = -5:-1,
  n_records = as.integer(table(d$ev)[as.character(-5:-1)]),
  n_vaccines = sapply(-5:-1, function(t) length(unique(d$Vaccine[d$ev == t])))
)
lead_desc$is_reference <- lead_desc$event_time == -1
write.csv(lead_desc, file.path(out_dir,"diag_pretrend_coverage.csv"), row.names=FALSE, fileEncoding="UTF-8")
cat("=== PRETREND COVERAGE ===\n"); print(lead_desc); cat("\n")

# ---- 5. 截尾端点占比 ----
trunc <- data.frame(
  item = c("t_eq_+5_bin_n","t_eq_+5_bin_share","t_ge_+5_raw_n","t_eq_-5_bin_n","total_n",
           "n_event_cells","cells_ge_1000"),
  value = c(sum(d$ev == 5), round(sum(d$ev == 5)/nrow(d),4), sum(d$t_rel >= 5),
            sum(d$ev == -5), nrow(d),
            length(unique(d$ev)), sum(table(d$ev) >= 1000))
)
write.csv(trunc, file.path(out_dir,"diag_truncation.csv"), row.names=FALSE, fileEncoding="UTF-8")
cat("=== TRUNCATION ===\n"); print(trunc); cat("\n")
cat("DONE\n")
