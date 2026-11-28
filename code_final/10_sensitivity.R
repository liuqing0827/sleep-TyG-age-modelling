# ============================================================
# 08_sensitivity.R
# 敏感性分析：Model 4 = 年龄 3 df 样条
# 数据：imp_fast.rds + 原始数据.xlsx
# 输出：Sensitivity_results.xlsx；Figure5_Sensitivity.pdf/png
# ============================================================
suppressMessages({
  library(mice); library(dplyr); library(splines)
  library(readxl); library(writexl); library(ggplot2); library(sandwich)
})

setwd("C:/Users/HUAWEI/Desktop/周末补觉")

imp  <- readRDS("imp_fast.rds")
dats <- complete(imp, "all")
raw  <- as.data.frame(read_excel("原始数据.xlsx"))

# ---------- 1. 日期解析（精确年龄） ----------
parse_date <- function(x) {
  x <- trimws(as.character(x))
  out <- as.Date(rep(NA_character_, length(x)))
  num <- suppressWarnings(as.numeric(x))
  is_serial <- !is.na(num) & num > 30000 & num < 60000
  out[is_serial] <- as.Date(num[is_serial], origin = "1899-12-30")
  is_cn <- grepl("年", x)
  if (any(is_cn)) {
    y <- gsub("年", "-", x[is_cn]); y <- gsub("月", "-", y); y <- gsub("日", "", y)
    out[is_cn] <- as.Date(y)
  }
  is_slash <- grepl("^[0-9]{4}/", x)
  if (any(is_slash)) out[is_slash] <- as.Date(x[is_slash], format = "%Y/%m/%d")
  is_dash <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)
  if (any(is_dash)) out[is_dash] <- as.Date(x[is_dash])
  out
}
raw$survey_date <- parse_date(raw$日期)
raw$birth_date  <- parse_date(raw$出生日期)
raw$age_precise <- as.numeric(raw$survey_date - raw$birth_date) / 365.25

# ---------- 2. 额外变量 ----------
extra <- raw %>%
  transmute(
    id = as.character(个人编码),
    income = 年收入,
    nap_wd_h = 学习午休总分钟 / 60,
    nap_we_h = 休息日午休总分钟 / 60,
    sleep_onset = factor(孩子入睡困难),
    snoring = factor(是否打鼾),
    unrefreshed = factor(孩子起床后觉得没有休息好),
    age_precise = age_precise,
    county = substr(id, 1, 6),
    school = substr(id, 1, 9)
  )

dats <- lapply(dats, function(d) {
  d$id <- as.character(d$id)
  d <- left_join(d, extra, by = "id")
  d$income_num <- suppressWarnings(as.numeric(as.character(d$income)))
  d$income_missing <- as.integer(is.na(d$income))
  d$total_sleep_avg <- ((d$weekday_sleep + d$nap_wd_h) * 5 +
                          (d$weekend_sleep + d$nap_we_h) * 2) / 7
  d
})

# ---------- 3. 工具函数 ----------
core <- "sex + region + MVPA + passive_smoking + father_edu + mother_edu + birth_weight"

mi_fit <- function(f, term, data = dats) {
  fs <- as.formula(f)
  fits <- lapply(data, function(d) lm(fs, data = d))
  s <- summary(pool(as.mira(fits)), conf.int = TRUE)
  r <- s[s$term == term, ]
  data.frame(beta = r$estimate, SE = r$std.error,
             CI_low = r$conf.low, CI_high = r$conf.high,
             P = r$p.value, n = nrow(data[[1]]))
}

# ---------- 4. 完整病例数据 ----------
raw$TyG <- log((raw$血糖 * 18 * raw$甘油三酯 * 88.57) / 2)
raw$weekday_sleep <- raw$总睡眠时长学习
raw$weekend_sleep <- raw$总睡眠时长休息
raw$average_sleep <- (raw$weekday_sleep * 5 + raw$weekend_sleep * 2) / 7
raw$age <- raw$年龄
raw$sex <- factor(raw$性别, levels = c(1, 2), labels = c("Male", "Female"))
raw$region <- factor(raw$省份)
recode_edu <- function(x) {
  x <- suppressWarnings(as.numeric(as.character(x)))
  factor(dplyr::case_when(
    x %in% 1:3 ~ "Low", x == 4 ~ "Medium", x %in% 5:8 ~ "High",
    TRUE ~ NA_character_), levels = c("Low", "Medium", "High"))
}
raw$father_edu <- recode_edu(raw$父亲文化程度)
raw$mother_edu <- recode_edu(raw$母亲文化程度)
raw$passive_smoking <- factor(raw$被动吸烟)
raw$birth_weight <- raw$出生体重
raw$bmi <- raw$体质指数
raw$waist <- raw$腰围
raw$county <- substr(raw$个人编码, 1, 6)
raw$school <- substr(raw$个人编码, 1, 9)

cc_vars <- c("TyG", "weekday_sleep", "weekend_sleep", "average_sleep",
             "age", "sex", "region", "MVPA", "passive_smoking",
             "father_edu", "mother_edu", "birth_weight", "county", "school")
cc <- raw[complete.cases(raw[, cc_vars]), ]
cat("Complete-case n =", nrow(cc), "\n")

# ---------- 5. 情景 ----------
exposures <- c(weekday_sleep = "Weekday sleep",
               weekend_sleep = "Weekend sleep",
               average_sleep = "Average sleep")
res <- list()
add <- function(expo, scenario, r) {
  res[[length(res) + 1]] <<- data.frame(Exposure = expo, Scenario = scenario, r)
}

for (v in names(exposures)) {
  expo <- exposures[[v]]
  f_main <- paste0("TyG ~ ", v, " + ns(age,3) + ", core)
  
  # 主模型
  add(expo, "Main model (Model 4)", mi_fit(f_main, v))
  
  # 完整病例
  m <- lm(as.formula(f_main), data = cc)
  add(expo, "Complete case", data.frame(
    beta = coef(m)[v], SE = sqrt(diag(vcov(m)))[v],
    CI_low = confint(m)[v, 1], CI_high = confint(m)[v, 2],
    P = summary(m)$coefficients[v, 4], n = nrow(cc)))
  
  # 收入报告者
  dats_inc <- lapply(dats, function(d) d[!is.na(d$income), ])
  add(expo, "Income reporters", mi_fit(f_main, v, dats_inc))
  
  # 收入报告者 + 调整收入
  add(expo, "Income reporters + income adjustment",
      mi_fit(paste0(f_main, " + income_num"), v, dats_inc))
  
  # 全样本 + 缺失指示变量
  add(expo, "Full sample + missing indicator",
      mi_fit(paste0(f_main, " + income_missing"), v))
  
  # BMI / 腰围
  add(expo, "+ BMI", mi_fit(paste0(f_main, " + bmi"), v))
  add(expo, "+ Waist", mi_fit(paste0(f_main, " + waist"), v))
  add(expo, "+ BMI + waist", mi_fit(paste0(f_main, " + bmi + waist"), v))
  
  # 午休
  add(expo, "+ Naps", mi_fit(paste0(f_main, " + nap_wd_h + nap_we_h"), v))
  
  # 睡眠质量
  add(expo, "+ Sleep quality",
      mi_fit(paste0(f_main, " + sleep_onset + snoring + unrefreshed"), v))
  
  # 精确年龄
  add(expo, "Exact age (4-df spline)",
      mi_fit(paste0("TyG ~ ", v, " + ns(age_precise,4) + ", core), v))
  
  # 5–13 h 限制
  dats_res <- lapply(dats, function(d)
    d[d$weekday_sleep >= 5 & d$weekday_sleep <= 13 &
        d$weekend_sleep >= 5 & d$weekend_sleep <= 13, ])
  add(expo, "Sleep 5-13 h", mi_fit(f_main, v, dats_res))
}

# 总睡眠（含午休）作为暴露，仅平均睡眠
add("Average sleep", "Total sleep incl. naps",
    mi_fit(paste0("TyG ~ total_sleep_avg + ns(age,3) + ", core), "total_sleep_avg"))

tab <- bind_rows(res) %>%
  mutate(across(c(beta, SE, CI_low, CI_high, P), ~ round(.x, 4)))
print(tab, row.names = FALSE)

# ---------- 6. 聚类稳健 SE（完整病例） ----------
cluster_res <- list()
for (v in names(exposures)) {
  f <- paste0("TyG ~ ", v, " + ns(age,3) + ", core)
  m <- lm(as.formula(f), data = cc)
  b <- coef(m)[v]; se <- sqrt(diag(vcov(m)))[v]
  sec <- sqrt(diag(vcovCL(m, cluster = cc$county, type = "HC1")))[v]
  ses <- sqrt(diag(vcovCL(m, cluster = cc$school, type = "HC1")))[v]
  cluster_res[[length(cluster_res) + 1]] <- data.frame(
    Exposure = exposures[[v]], beta = b,
    naive_SE = se, naive_P = 2 * pnorm(-abs(b / se)),
    county_SE = sec, county_CI_low = b - 1.96 * sec,
    county_CI_high = b + 1.96 * sec, county_P = 2 * pnorm(-abs(b / sec)),
    school_SE = ses, school_P = 2 * pnorm(-abs(b / ses)),
    n = nrow(cc))
}
cluster_tab <- bind_rows(cluster_res) %>%
  mutate(across(where(is.numeric), ~ round(.x, 4)))
print(cluster_tab, row.names = FALSE)

write_xlsx(list("Sensitivity" = tab, "Cluster SE" = cluster_tab),
           "Sensitivity_results.xlsx")

# ---------- 7. 森林图（平均睡眠） ----------
suppressMessages({
  library(readxl); library(dplyr); library(ggplot2)
})

setwd("C:/Users/HUAWEI/Desktop/周末补觉")
tab <- as.data.frame(read_excel("Sensitivity_results.xlsx", sheet = "Sensitivity"))

d <- tab %>%
  filter(Exposure == "Average sleep") %>%
  mutate(
    Scenario = factor(Scenario, levels = rev(unique(Scenario))),
    group = case_when(
      grepl("BMI|Waist", Scenario) ~ "Adiposity-adjusted",
      grepl("Income", Scenario)    ~ "Income-related",
      grepl("Main", Scenario)      ~ "Main",
      TRUE                         ~ "Other sensitivity"
    ),
    p_fmt = ifelse(P < 0.001, "<0.001", sprintf("%.3f", P)),
    label = sprintf("%.3f (%.3f, %.3f); P=%s",
                    beta, CI_low, CI_high, p_fmt)
  )

cols <- c("Main" = "#2a78d6",
          "Other sensitivity" = "#7f7f7c",
          "Adiposity-adjusted" = "#eb6834",
          "Income-related" = "#1baf7a")

p <- ggplot(d, aes(x = beta, y = Scenario, colour = group)) +
  geom_vline(xintercept = 0, linetype = "dashed",
             colour = "grey45", linewidth = 0.4) +
  geom_errorbar(aes(xmin = CI_low, xmax = CI_high),
                width = 0.18, linewidth = 0.55, orientation = "y") +
  geom_point(size = 2.4) +
  # 右侧数值列
  geom_text(aes(x = 0.032, label = label),
            hjust = 0, size = 2.9, colour = "grey20") +
  scale_colour_manual(values = cols, name = NULL) +
  scale_x_continuous(limits = c(-0.02, 0.062),
                     breaks = seq(-0.01, 0.02, 0.01)) +
  labs(x = "β (95% CI) per 1-h increase", y = NULL,
       title = "Sensitivity analyses for average sleep duration",
       subtitle = "Right-hand text: β (95% CI); model-based P. Adiposity-adjusted estimates are direct effects.",
       caption = "*BMI + waist: model-based P = 0.025; county-cluster P = 0.129 (complete-case model).") +
  theme_classic(base_size = 10) +
  theme(
    legend.position = "top",
    legend.key.width = unit(16, "pt"),
    panel.grid.major.x = element_line(colour = "grey93", linewidth = 0.3),
    axis.line = element_line(colour = "grey35", linewidth = 0.4),
    axis.text.y = element_text(size = 9),
    plot.title = element_text(face = "bold", size = 11),
    plot.subtitle = element_text(size = 8.5, colour = "grey30"),
    plot.caption = element_text(size = 7.5, colour = "grey30", hjust = 0),
    plot.margin = margin(5, 10, 5, 5)
  )

ggsave("Figure5_Sensitivity_labels.pdf", p, width = 11.5, height = 6)
ggsave("Figure5_Sensitivity_labels.png", p, width = 11.5, height = 6, dpi = 300)
