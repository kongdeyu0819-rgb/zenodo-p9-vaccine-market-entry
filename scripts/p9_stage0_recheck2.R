# P9 中国疫苗进入｜阶段零复核 v2：补聚类SE、粗DID共线诊断、样本口径核对
suppressMessages(library(readxl))
raw_path <- Sys.getenv("P9_DATA")
out_dir  <- Sys.getenv("P9_OUT")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

df0 <- read_xlsx(raw_path, sheet = "Vaccine Purchase Data")
df0$price <- as.numeric(df0$`Price per Dose in USD`)

# 手动 cluster-robust SE（按疫苗聚类，CR1 小样本修正）
vcov_cluster <- function(model, cl) {
  mf <- model.frame(model)
  X  <- model.matrix(model)
  u  <- residuals(model)
  ridx <- as.integer(rownames(mf))
  clv <- as.factor(cl[ridx])
  G <- nlevels(clv); n <- nrow(X); k <- ncol(X)
  meat <- matrix(0, k, k)
  for (g in levels(clv)) {
    idx <- clv == g
    Xg <- X[idx, , drop = FALSE]
    ug <- u[idx]
    if (sum(idx) > 0) meat <- meat + crossprod(Xg, ug %*% t(ug)) %*% Xg
  }
  bread <- solve(crossprod(X))
  c_adj <- (G / (G - 1)) * ((n - 1) / (n - k))
  list(V = c_adj * bread %*% meat %*% bread, G = G, n = n, k = k)
}
cluster_summary <- function(model, cl, term) {
  cv <- vcov_cluster(model, cl)
  b <- coef(model)[term]
  se <- sqrt(cv$V[term, term])
  c(se = se, t = b/se, p = 2*pt(-abs(b/se), df = cv$G - 1),
    lo = b - qt(0.975, cv$G - 1)*se, hi = b + qt(0.975, cv$G - 1)*se,
    G = cv$G)
}

kw <- c("sinovac", "cnBG", "chengdu institute", "beijing institute",
        "shanghai institute", "wuhan institute", "changchun", "chinese institute",
        "walvax", "xiamen innovax", "hualan", "china national biotech",
        "dalian hissen", "liaoning chengda", "beijing minhai", "zhejiang pukang",
        "bioKangtai", "canSino", "anhui zhifei", "north china pharmaceutical")
pat <- paste(kw, collapse = "|")
df0$china_kw <- grepl(pat, df0$Manufacturer, ignore.case = TRUE)

# 对齐预检 N：先看两种样本口径
for (label in c("drop_nonpositive", "keep_nonpositive")) {
  df <- if (label == "drop_nonpositive") {
    d <- df0[!is.na(df0$price) & df0$price > 0, ]; d$lnp <- log(d$price); d
  } else {
    d <- df0[!is.na(df0$price) & df0$price > 0, ]; d$lnp <- log(d$price); d
  }
  vid <- unique(df$Vaccine[df$china_kw])
  sub <- df[df$Vaccine %in% vid, ]
  m <- lm(lnp ~ china_kw + factor(Vaccine) + factor(Year) +
            factor(`Procurement Mechanism`) + factor(`Income Group`), data = sub)
  cs <- cluster_summary(m, sub$Vaccine, "china_kwTRUE")
  cat("\n=== GAP", label, "===\n")
  cat("N:", nobs(m), " vaccines:", length(vid), " china rec:", sum(sub$china_kw), "\n")
  cat("coef:", coef(m)["china_kwTRUE"], " clusterSE:", cs["se"], " p:", cs["p"],
      " CI: [", cs["lo"], ",", cs["hi"], "]\n")
}

# 用最终口径（drop nonpositive）跑白名单口径并落盘
df <- df0[!is.na(df0$price) & df0$price > 0, ]; df$lnp <- log(df$price)
whitelist <- read.csv("C:/temp/p9/out/whitelist_used.csv", stringsAsFactors = FALSE)$Manufacturer
df$china_wl <- toupper(trimws(df$Manufacturer)) %in% toupper(whitelist)
vid_wl <- unique(df$Vaccine[df$china_wl])
sub2 <- df[df$Vaccine %in% vid_wl, ]
m1b <- lm(lnp ~ china_wl + factor(Vaccine) + factor(Year) +
            factor(`Procurement Mechanism`) + factor(`Income Group`), data = sub2)
csb <- cluster_summary(m1b, sub2$Vaccine, "china_wlTRUE")
cat("\n=== GAP WHITELIST (cluster) ===\n")
cat("N:", nobs(m1b), " vaccines:", length(vid_wl), " china rec:", sum(sub2$china_wl), "\n")
cat("coef:", coef(m1b)["china_wlTRUE"], " clusterSE:", csb["se"], " p:", csb["p"],
      " pct:", 100*(exp(coef(m1b)["china_wlTRUE"])-1), "%\n")

# 粗 DID：打印完整系数表 + 秩诊断
entry <- tapply(df$Year[df$china_wl], df$Vaccine[df$china_wl], min)
df$has_china <- as.numeric(df$Vaccine %in% names(entry))
df$entry_year <- ifelse(df$Vaccine %in% names(entry), as.numeric(entry[df$Vaccine]), NA)
df$post <- as.numeric(!is.na(df$entry_year) & df$Year >= df$entry_year)
m2 <- lm(lnp ~ has_china * post + factor(Vaccine) + factor(Year), data = df)
cat("\n=== CRUDE DID FULL COEF TABLE ===\n")
print(summary(m2)$coefficients)
cat("aliased (NA coef):", paste(names(coef(m2))[is.na(coef(m2))], collapse = ", "), "\n")
cat("model matrix rank:", qr(model.matrix(m2))$rank, " of cols:", ncol(model.matrix(m2)), "\n")
write.csv(data.frame(term = rownames(summary(m2)$coefficients), summary(m2)$coefficients,
                     row.names = NULL),
          file.path(out_dir, "recheck_crude_did_full.csv"), row.names = FALSE, fileEncoding = "UTF-8")

cat("\nDONE\n")
