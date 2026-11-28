# ============================================================
# 02_main_table.R
# M1–M5 × 三个暴露
# M4 = 3 df 自然样条（主模型）；M5 = 年龄哑变量（补充）
# 输出：主表_重跑.xlsx
# ============================================================
suppressMessages({
  library(mice); library(dplyr); library(splines); library(writexl)
})

base_dir <- "C:/Users/HUAWEI/Desktop/周末补觉"
setwd(base_dir)

imp  <- readRDS("imp_fast.rds")
dats <- complete(imp, "all")

core <- "sex + region + MVPA + passive_smoking + father_edu + mother_edu + birth_weight"

forms <- function(v) list(
  M1 = paste("TyG ~", v),
  M2 = paste("TyG ~", v, "+ age + sex + region"),
  M3 = paste("TyG ~", v, "+ age +", core),
  M4 = paste("TyG ~", v, "+ ns(age, 3) +", core),
  M5 = paste("TyG ~", v, "+ factor(age) +", core)
)

fit_pool <- function(f, term) {
  fs <- as.formula(f)
  fits <- lapply(dats, function(d) lm(fs, data = d))
  s <- summary(pool(as.mira(fits)), conf.int = TRUE)
  r <- s[s$term == term, ]
  data.frame(beta = r$estimate, SE = r$std.error,
             CI_low = r$conf.low, CI_high = r$conf.high,
             P = r$p.value, n = nrow(dats[[1]]))
}

exposures <- c(weekday_sleep = "Weekday sleep",
               weekend_sleep = "Weekend sleep",
               average_sleep = "Average sleep")

tab <- bind_rows(lapply(names(exposures), function(v) {
  fs <- forms(v)
  bind_rows(lapply(names(fs), function(m) {
    r <- fit_pool(fs[[m]], v)
    data.frame(Exposure = exposures[[v]], Model = m, r)
  }))
}))

tab <- tab %>%
  mutate(across(c(beta, SE, CI_low, CI_high, P), ~ round(.x, 4)))

print(tab, row.names = FALSE)

main_tab <- tab %>% filter(Model %in% c("M1", "M2", "M3", "M4"))
supp_tab <- tab %>% filter(Model == "M5")

write_xlsx(list("主表_M1-M4" = main_tab,
                "补充_M5_哑变量" = supp_tab),
           "主表_重跑.xlsx")

# ===== 完整病例 + 区县聚类 SE（不依赖 analysis_frame.rds）=====
raw <- as.data.frame(readxl::read_excel("原始数据.xlsx"))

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
raw$county <- substr(raw$个人编码, 1, 6)

cc_vars <- c("TyG", "weekday_sleep", "weekend_sleep", "average_sleep",
             "age", "sex", "region", "MVPA", "passive_smoking",
             "father_edu", "mother_edu", "birth_weight", "county")
cc <- raw[complete.cases(raw[, cc_vars]), ]

cca <- bind_rows(lapply(c("weekday_sleep", "weekend_sleep", "average_sleep"), function(v) {
  bind_rows(lapply(c("M4", "M5"), function(m) {
    fit <- lm(as.formula(forms(v)[[m]]), data = cc)
    b   <- coef(fit)[v]
    se  <- sqrt(diag(vcov(fit)))[v]
    sec <- sqrt(diag(sandwich::vcovCL(fit, cluster = cc$county, type = "HC1")))[v]
    data.frame(
      Exposure = v, Model = m,
      beta = b, naive_SE = se,
      county_SE = sec,
      county_CI_low = b - 1.96 * sec,
      county_CI_high = b + 1.96 * sec,
      n = nrow(cc)
    )
  }))
}))

write_xlsx(list(
  "主表_M1-M4" = main_tab,
  "补充_M5_哑变量" = supp_tab,
  "完整病例_聚类SE" = cca
), "主表_重跑.xlsx")
