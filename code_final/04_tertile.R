# ============================================================
# 03_tertile.R
# 三分位分析：M3 线性年龄 / M4 样条年龄 / M5 年龄哑变量
# 数据：imp_fast.rds（修正版 MI）
# 输出：三分位_重跑.xlsx
# ============================================================
suppressMessages({
  library(mice); library(dplyr); library(splines); library(writexl)
})

setwd("C:/Users/HUAWEI/Desktop/周末补觉")
imp  <- readRDS("imp_fast.rds")
dats <- complete(imp, "all")

core <- "sex + region + MVPA + passive_smoking + father_edu + mother_edu + birth_weight"

# 在每个插补集内切三分位（睡眠无缺失，切点一致）
dats <- lapply(dats, function(d) {
  d %>% mutate(
    wd_t  = factor(ntile(weekday_sleep, 3), levels = 1:3, labels = c("T1","T2","T3")),
    we_t  = factor(ntile(weekend_sleep, 3), levels = 1:3, labels = c("T1","T2","T3")),
    avg_t = factor(ntile(average_sleep, 3), levels = 1:3, labels = c("T1","T2","T3")),
    wd_n  = as.numeric(wd_t),
    we_n  = as.numeric(we_t),
    avg_n = as.numeric(avg_t)
  )
})

fit_pool <- function(f, terms) {
  fs <- as.formula(f)
  fits <- lapply(dats, function(d) lm(fs, data = d))
  s <- summary(pool(as.mira(fits)), conf.int = TRUE)
  s[s$term %in% terms, c("term","estimate","conf.low","conf.high","p.value")]
}

expo <- list(
  weekday = list(t = "wd_t",  n = "wd_n"),
  weekend = list(t = "we_t",  n = "we_n"),
  average = list(t = "avg_t", n = "avg_n")
)

res <- list()
for (e in names(expo)) {
  tt <- expo[[e]]$t
  nn <- expo[[e]]$n
  
  # T2/T3 vs T1
  specs <- list(
    M3 = paste("TyG ~", tt, "+ age +", core),
    M4 = paste("TyG ~", tt, "+ ns(age,3) +", core),
    M5 = paste("TyG ~", tt, "+ factor(age) +", core)
  )
  for (m in names(specs)) {
    r <- fit_pool(specs[[m]], c(paste0(tt, "T2"), paste0(tt, "T3")))
    for (i in seq_len(nrow(r))) {
      res[[length(res) + 1]] <- data.frame(
        Exposure = e, Model = m, Term = r$term[i],
        beta = round(r$estimate[i], 4),
        CI_low = round(r$conf.low[i], 4),
        CI_high = round(r$conf.high[i], 4),
        P = round(r$p.value[i], 4)
      )
    }
  }
  
  # P for trend
  tr <- list(
    M3 = paste("TyG ~", nn, "+ age +", core),
    M4 = paste("TyG ~", nn, "+ ns(age,3) +", core),
    M5 = paste("TyG ~", nn, "+ factor(age) +", core)
  )
  for (m in names(tr)) {
    r <- fit_pool(tr[[m]], nn)
    res[[length(res) + 1]] <- data.frame(
      Exposure = e, Model = m, Term = "P for trend",
      beta = round(r$estimate, 4),
      CI_low = round(r$conf.low, 4),
      CI_high = round(r$conf.high, 4),
      P = round(r$p.value, 4)
    )
  }
}

tab <- bind_rows(res)
print(tab, row.names = FALSE)
write_xlsx(list("三分位_重跑" = tab), "三分位_重跑.xlsx")
