# ============================================================
# 12_table1_age_specific.R
# 重做 Table 1：年龄别睡眠分类 + 按 7–12 / 13–17 分层
# 父母教育：1–3=Low，4=Medium，5–8=High
# 输出：Table1_age_specific.xlsx；Table1_by_age_band.xlsx
# ============================================================
suppressMessages({
  library(readxl); library(dplyr); library(tableone); library(writexl)
})

setwd("C:/Users/HUAWEI/Desktop/周末补觉")
d <- as.data.frame(read_excel("原始数据.xlsx"))

# ---------- 1. 父母教育重编码 ----------
recode_edu <- function(x) {
  x <- suppressWarnings(as.numeric(as.character(x)))
  factor(
    dplyr::case_when(
      x %in% 1:3 ~ "Low",
      x == 4     ~ "Medium",
      x %in% 5:8 ~ "High",
      TRUE       ~ NA_character_
    ),
    levels = c("Low", "Medium", "High")
  )
}

# ---------- 2. 基础变量 ----------
d <- d %>%
  mutate(
    age = 年龄,
    sex = factor(性别, levels = c(1, 2), labels = c("Male", "Female")),
    province = factor(省份, levels = c(15, 32, 37, 44, 52),
                      labels = c("Inner Mongolia", "Jiangsu", "Shandong",
                                 "Guangdong", "Guizhou")),
    father_edu = recode_edu(父亲文化程度),
    mother_edu = recode_edu(母亲文化程度),
    passive_smoking = factor(被动吸烟),
    sleep_onset = factor(孩子入睡困难),
    snoring = factor(是否打鼾),
    unrefreshed = factor(孩子起床后觉得没有休息好),
    income = 年收入,
    waist = 腰围,
    sbp = 收缩压,
    dbp = 舒张压,
    glucose = 血糖,
    tc = 总胆固醇,
    tg = 甘油三酯,
    hdl = 高密度胆固醇,
    ldl = 低密度胆固醇,
    mvpa = MVPA,
    weekday_sleep = 总睡眠时长学习,
    weekend_sleep = 总睡眠时长休息,
    average_sleep = (weekday_sleep * 5 + weekend_sleep * 2) / 7,
    weekday_nap = 学习午休总分钟,
    weekend_nap = 休息日午休总分钟,
    TyG = log((血糖 * 18 * 甘油三酯 * 88.57) / 2)
  )

# ---------- 3. BMI 儿科界值 ----------
cut <- as.data.frame(read_excel("pediatric_cutoffs.xlsx", sheet = "BMI"))
d <- d %>%
  mutate(sex_chr = ifelse(性别 == 1, "Male", "Female")) %>%
  left_join(cut, by = c("sex_chr" = "sex", "age" = "age")) %>%
  mutate(
    bmi_cat = case_when(
      `体质指数` <  bmi_lower_cut      ~ "Underweight",
      `体质指数` <  bmi_overweight_cut ~ "Normal",
      `体质指数` <  bmi_obesity_cut    ~ "Overweight",
      TRUE                             ~ "Obesity"
    ),
    bmi_cat = factor(bmi_cat,
                     levels = c("Underweight", "Normal", "Overweight", "Obesity"))
  )

# ---------- 4. 年龄别睡眠分类 ----------
d <- d %>%
  mutate(
    rec_low  = ifelse(age <= 12, 9, 8),
    rec_high = ifelse(age <= 12, 12, 10),
    sleep_cat = factor(
      ifelse(average_sleep < rec_low, "Below recommendation",
             ifelse(average_sleep > rec_high, "Above recommendation",
                    "Within recommendation")),
      levels = c("Below recommendation", "Within recommendation", "Above recommendation")
    ),
    age_band = factor(ifelse(age <= 12, "7-12", "13-17"),
                      levels = c("7-12", "13-17"))
  )

cat("父母教育分布：\n")
print(table(d$father_edu, useNA = "ifany"))
print(table(d$mother_edu, useNA = "ifany"))

cat("\n年龄别分类人数：\n"); print(table(d$sleep_cat))
cat("\n年龄带 × 分类：\n"); print(table(d$age_band, d$sleep_cat))

# ---------- 5. Table 1 变量 ----------
vars <- c("age", "出生体重", "income", "waist", "sbp", "dbp", "glucose",
          "tc", "tg", "hdl", "ldl", "mvpa",
          "weekday_sleep", "weekend_sleep", "average_sleep",
          "weekday_nap", "weekend_nap", "TyG",
          "sex", "father_edu", "mother_edu", "bmi_cat", "province",
          "sleep_onset", "snoring", "unrefreshed", "passive_smoking")

factor_vars <- c("sex", "father_edu", "mother_edu", "bmi_cat", "province",
                 "sleep_onset", "snoring", "unrefreshed", "passive_smoking")
nonnormal  <- c("income", "tg", "mvpa", "weekday_nap", "weekend_nap")

# ---------- 6. 主表：年龄别分类 ----------
tab_main <- CreateTableOne(
  vars = vars, strata = "sleep_cat", data = d,
  factorVars = factor_vars,
  test = TRUE, addOverall = TRUE
)

cat("\n===== Table 1（年龄别分类）=====\n")
print(tab_main,
      nonnormal = nonnormal,
      printToggle = FALSE, noSpaces = TRUE,
      smd = FALSE, showAllLevels = TRUE)

out_main <- as.data.frame(
  print(tab_main,
        nonnormal = nonnormal,
        printToggle = FALSE, noSpaces = TRUE,
        smd = FALSE, showAllLevels = TRUE)
)
out_main <- cbind(Characteristic = rownames(out_main), out_main)
write_xlsx(list("Table1_age_specific" = out_main), "Table1_age_specific.xlsx")

# ---------- 7. 补充表：按 7–12 / 13–17 分层 ----------
out_band <- list()

for (b in levels(d$age_band)) {
  sub <- d[d$age_band == b, ]
  
  tab_b <- CreateTableOne(
    vars = vars, strata = "sleep_cat", data = sub,
    factorVars = factor_vars,
    test = TRUE, addOverall = TRUE
  )
  
  cat("\n===== Table 1：", b, "岁 =====\n")
  print(tab_b,
        nonnormal = nonnormal,
        printToggle = FALSE, noSpaces = TRUE,
        smd = FALSE, showAllLevels = TRUE)
  
  out_b <- as.data.frame(
    print(tab_b,
          nonnormal = nonnormal,
          printToggle = FALSE, noSpaces = TRUE,
          smd = FALSE, showAllLevels = TRUE)
  )
  out_b <- cbind(Characteristic = rownames(out_b), out_b)
  out_band[[b]] <- out_b
}

write_xlsx(out_band, "Table1_by_age_band.xlsx")
