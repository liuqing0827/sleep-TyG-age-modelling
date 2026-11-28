# ============================================================
# 01_impute.R
# 重做多重插补：暴露 + 结局 + 协变量 + 辅助变量
# 输出：imp_fast.rds
# ============================================================
suppressMessages({
  library(readxl); library(dplyr); library(mice)
})

base_dir <- "C:/Users/HUAWEI/Desktop/周末补觉"
setwd(base_dir)

raw <- as.data.frame(read_excel("原始数据.xlsx"))

# 父母教育三分类：1-3=Low，4=Medium，5-8=High
recode_edu <- function(x) {
  x <- suppressWarnings(as.numeric(as.character(x)))
  factor(dplyr::case_when(
    x %in% 1:3 ~ "Low",
    x == 4     ~ "Medium",
    x %in% 5:8 ~ "High",
    TRUE       ~ NA_character_
  ), levels = c("Low", "Medium", "High"))
}

d <- raw %>%
  transmute(
    id = as.character(个人编码),
    age = 年龄,
    sex = factor(性别, levels = c(1, 2), labels = c("Male", "Female")),
    region = factor(省份),
    weekday_sleep = 总睡眠时长学习,
    weekend_sleep = 总睡眠时长休息,
    average_sleep = (总睡眠时长学习 * 5 + 总睡眠时长休息 * 2) / 7,
    MVPA = MVPA,
    birth_weight = 出生体重,
    height = 身高,
    weight = 体重,
    bmi = 体质指数,
    waist = 腰围,
    sbp = 收缩压,
    dbp = 舒张压,
    hdl_c = 高密度胆固醇,
    ldl_c = 低密度胆固醇,
    father_edu = recode_edu(父亲文化程度),
    mother_edu = recode_edu(母亲文化程度),
    passive_smoking = factor(被动吸烟),
    TyG = log((血糖 * 18 * 甘油三酯 * 88.57) / 2)
  )

vars <- c("age", "sex", "region", "weekday_sleep", "weekend_sleep", "average_sleep",
          "MVPA", "birth_weight", "height", "weight", "bmi", "waist", "sbp", "dbp",
          "hdl_c", "ldl_c", "TyG", "father_edu", "mother_edu", "passive_smoking")
dat <- d[, c("id", vars)]

cont <- c("MVPA", "birth_weight", "height", "weight", "bmi", "waist", "sbp", "dbp", "ldl_c")
ord  <- c("father_edu", "mother_edu")
bin  <- "passive_smoking"

ini <- mice(dat, maxit = 0, printFlag = FALSE)
meth <- ini$method
meth[] <- ""
meth[cont] <- "pmm"
meth[ord]  <- "cart"     # 三分类教育用 CART；若用有序 logistic 可改 "polr"
meth[bin]  <- "logreg"

pm <- ini$predictorMatrix
pm[,] <- 0

# 暴露：weekday + weekend；average 是二者的线性组合，不重复放，避免共线
preds <- setdiff(vars, "average_sleep")
for (v in c(cont, ord, bin)) pm[v, setdiff(preds, v)] <- 1
pm[, "id"] <- 0
pm["id", ] <- 0

set.seed(20261124)
imp <- mice(dat, m = 20, maxit = 10, method = meth, predictorMatrix = pm,
            seed = 20261124, printFlag = TRUE)

saveRDS(imp, "imp_fast.rds")
print(imp$loggedEvents)
