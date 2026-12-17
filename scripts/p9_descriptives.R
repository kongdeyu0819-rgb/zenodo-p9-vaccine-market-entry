## P9 descriptives for Table 1 and Setting section
suppressMessages(library(readxl))
out_dir <- Sys.getenv("P9_OUT"); raw <- Sys.getenv("P9_DATA")

df <- read_xlsx(raw, sheet = "Vaccine Purchase Data")
df$Year  <- as.numeric(df$Year)
df$price <- as.numeric(df$`Price per Dose in USD`)
df <- df[!is.na(df$price) & df$price > 0, ]
df$lnp <- log(df$price)

wl <- c("Sinovac Biotech Co. Ltd",
        "Beijing Institute of Biological Products Co., Ltd. (CNBG Subsidiary)",
        "Chengdu Institute of Biological Products Co.,Ltd",
        "Wuhan Institute of Biological Products Co.,Ltd (CNBG Subsidiary)",
        "Chinese Institute of Medical Biology","Walvax","China National Biotech Group",
        "Shanghai Institute of Biological Products Co.,Ltd (CNBG Subsidiary)",
        "CanSino Biologicals",
        "Changchun Keygen Biological Products Co.,Ltd (CNBG Subsidiary)","BioKangtai",
        "Dalian Hissen","Xiamen Innovax Biotech Co. Ltd.","Changsheng Bio-Technology",
        "Lanzhou Institute of Biological Products Co.,Ltd (CNBG Subsidiary)",
        "Zhejiang Pukang Biology","Beijing Minhai Biotec Group",
        "Hualan Biological Bacterin Co., Ltd",
        "Changchun Institute of Biological Products Co. Ltd. (CNBG Subsidiary)",
        "Chengdu Kanghua","Liaoning Chengda Biotechnology",
        "North China Pharmaceutical Group","China National Biotech Group Tiantan",
        "Anhui Zhifei Longcom Biopharmaceutical")
df$china <- toupper(trimws(df$Manufacturer)) %in% toupper(wl)

## treated vaccines = vaccines ever supplied by a whitelisted Chinese manufacturer
tv <- sort(unique(df$Vaccine[df$china]))
d  <- df[df$Vaccine %in% tv, ]
d$post <- as.integer(d$china)

q <- function(x, p) as.numeric(quantile(x, p, na.rm = TRUE))
row <- function(item, value) data.frame(item = item, value = as.character(value))
R <- list()
addR <- function(...) R[[length(R)+1]] <<- row(...)

addR("raw_records_priced", nrow(df))
addR("raw_vaccines_priced", length(unique(df$Vaccine)))
addR("raw_manufacturers", length(unique(df$Manufacturer)))
addR("raw_countries", length(unique(df$`Country alias 2026`)))
addR("sample_records", nrow(d))
addR("sample_vaccines", length(tv))
addR("sample_countries", length(unique(d$`Country alias 2026`)))
addR("sample_manufacturers", length(unique(d$Manufacturer)))
addR("sample_years", paste0(min(d$Year), "-", max(d$Year)))
addR("china_records", sum(d$china))
addR("china_share_pct", round(100*mean(d$china), 1))
addR("price_median_usd", round(median(d$price), 3))
addR("price_p25_usd", round(q(d$price,.25), 3))
addR("price_p75_usd", round(q(d$price,.75), 3))
addR("price_cv_pct", round(100*sd(d$price)/mean(d$price), 1))
addR("lnp_mean", round(mean(d$lnp), 3))
addR("lnp_sd", round(sd(d$lnp), 3))
addR("price_median_china", round(median(d$price[d$china]), 3))
addR("price_median_nonchina", round(median(d$price[!d$china]), 3))
addR("events_distinct_entry_years", length(unique(d$Year[d$china & ave(d$china, d$Vaccine, FUN=function(z) seq_along(z))>=1])))
addR("vaccines_with_post_obs", length(unique(d$Vaccine[d$china])))
addR("never_treated_in_raw", length(setdiff(unique(df$Vaccine), tv)))
addR("pq_yes_share_pct", round(100*mean(toupper(as.character(d$`WHO PQ`))=="YES", na.rm=TRUE), 1))
addR("pq_china_no", sum(toupper(as.character(d$`WHO PQ`[d$china]))=="NO", na.rm=TRUE))
addR("pq_china_yes", sum(toupper(as.character(d$`WHO PQ`[d$china]))=="YES", na.rm=TRUE))
desc <- do.call(rbind, R)
write.csv(desc, file.path(out_dir,"descriptives_main.csv"), row.names=FALSE, fileEncoding="UTF-8")

tab <- function(v, nm) {
  t <- table(v, useNA="no"); t <- t[order(-t)]
  data.frame(group = nm, level = names(t), n = as.integer(t),
             pct = round(100*as.numeric(t)/sum(t),1), row.names=NULL)
}
b <- rbind(tab(d$`Income Group`,"income_group"),
           tab(d$`Procurement Mechanism`,"procurement_mechanism"),
           tab(d$Presentation,"presentation"),
           tab(toupper(as.character(d$`WHO PQ`)),"who_pq"),
           tab(d$`Gavi Non Gavi`,"gavi"),
           tab(d$Year,"year"))
write.csv(b, file.path(out_dir,"descriptives_breakdown.csv"), row.names=FALSE, fileEncoding="UTF-8")

cat("=== DESCRIPTIVES ===\n"); print(desc, row.names=FALSE)
cat("\n=== BREAKDOWN ===\n"); print(b, row.names=FALSE)
