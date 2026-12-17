# P9｜07 关键词22家敏感性附跑（修复版，按主控 2026-12-08 §2.2）
# 修复点：关键词口径用 grepl 子串匹配（对齐 p9_stage0_final.R 第65行），
#         而非误用 %in% 精确匹配；FE 规格与主口径逐项相同，不降规格。
suppressMessages({ library(readxl); library(sandwich) })
raw_path <- Sys.getenv("P9_DATA"); out_dir <- Sys.getenv("P9_OUT")

df <- suppressMessages(read_xlsx(raw_path, sheet="Vaccine Purchase Data"))
df$Year <- as.numeric(df$Year)
df$price <- as.numeric(df$`Price per Dose in USD`)
df <- df[!is.na(df$price) & df$price > 0, ]
df$lnp <- log(df$price)

# 关键词口径（子串 grepl，对齐阶段零正确口径）
kw <- c("sinovac","cnBG","chengdu institute","beijing institute","shanghai institute","wuhan institute",
        "changchun","chinese institute","walvax","xiamen innovax","hualan","china national biotech",
        "dalian hissen","liaoning chengda","beijing minhai","zhejiang pukang","bioKangtai","canSino",
        "anhui zhifei","north china pharmaceutical")
df$china_kw <- grepl(paste(kw, collapse="|"), df$Manufacturer, ignore.case=TRUE)

# 与主口径完全相同的样本构建（只用 china 标记口径不同）
tv <- unique(df$Vaccine[df$china_kw])
d <- df[df$Vaccine %in% tv, ]
cat("KW sample: N=", nrow(d), " vaccines=", length(tv),
    " china_rec=", sum(d$china_kw), "\n", sep="")

entry <- tapply(d$Year[d$china_kw], d$Vaccine[d$china_kw], min)
d$t_rel <- d$Year - as.numeric(entry[d$Vaccine])
d$ev <- pmax(-5, pmin(5, d$t_rel))
d$ev_f <- relevel(factor(d$ev), ref="-1")

# 与主口径完全相同的 FE 规格
f <- lnp ~ ev_f + factor(Vaccine) + factor(Year) +
           factor(`Procurement Mechanism`) + factor(`Income Group`)
m <- lm(f, data=d)
X <- model.matrix(m); qrX <- qr(X); co <- coef(m)
aliased <- names(co)[is.na(co)]
V <- vcovCL(m, cluster=d$Vaccine, type="HC1", cadjust=TRUE)
G <- length(unique(d$Vaccine)); tc <- qt(0.975, G-1)

# ATT = post 各期等权平均
post <- grep("^ev_f", names(co), value=TRUE)
post <- post[as.numeric(sub("ev_f","",post)) >= 0]
L <- rep(0, length(co)); names(L) <- names(co); L[post] <- 1/length(post)
att <- sum(L*co); se <- sqrt(as.numeric(t(L) %*% V %*% L))
p_att <- 2*pt(-abs(att/se), G-1)

# 前趋势 F
lead <- grep("^ev_f", names(co), value=TRUE)
lead <- lead[as.numeric(sub("ev_f","",lead)) < 0 & as.numeric(sub("ev_f","",lead)) != -1]
b <- co[lead]; W <- as.numeric(t(b) %*% solve(V[lead,lead,drop=FALSE]) %*% b); q <- length(lead)
F <- W/q; p_pre <- pf(F, q, G-1, lower.tail=FALSE)

res <- data.frame(spec="07_sensitivity_kw22_FIXED", att=att, pct=100*(exp(att)-1),
                  se=se, p_att=p_att, lo=att-tc*se, hi=att+tc*se,
                  pre_F=F, pre_p=p_pre, G=G, N=nobs(m),
                  n_post=length(post), n_lead=q,
                  matrix_rank=qrX$rank, n_cols=ncol(X),
                  aliased_terms=ifelse(length(aliased), paste(aliased,collapse=";"), "NONE"),
                  stringsAsFactors=FALSE)
cat("\n=== 07 FIXED RESULT ===\n")
print(res, row.names=FALSE)
write.csv(res, file.path(out_dir,"robustness_07_kw22_fixed.csv"), row.names=FALSE, fileEncoding="UTF-8")
cat("\nDONE\n")
