# ============================================================
# 09_exclusion_bias.R
# 优先：纳入 vs 排除者比较；否则：5–13h 限制内 vs 外
# ============================================================
suppressMessages({
  library(readxl); library(dplyr); library(tableone); library(writexl)
})

setwd("C:/Users/HUAWEI/Desktop/周末补觉")
pre_path <- "原始数据_未排除.xlsx"   # 改成你 15,673 文件的实际文件名

if (file.exists(pre_path)) {
  pre <- as.data.frame(read_excel(pre_path))
  pre <- pre %>%
    mutate(
      age = 年龄,
      sex = factor(性别, levels = c(1, 2), labels = c("Male", "Female")),
      weekday_sleep = 总睡眠时长学习,
      weekend_sleep = 总睡眠时长休息,
      avg_sleep = (weekday_sleep * 5 + weekend_sleep * 2) / 7,
      TyG = log((血糖 * 18 * 甘油三酯 * 88.57) / 2),
      bmi = 体质指数
    )
  
  pre$status <- with(pre, ifelse(
    age < 7 | age > 17, "Excluded: age",
    ifelse(is.na(weekday_sleep) | is.na(weekend_sleep) | is.na(TyG),
           "Excluded: missing sleep/TyG",
           ifelse(weekday_sleep < 4 | weekday_sleep > 14 |
                    weekend_sleep < 4 | weekend_sleep > 15,
                  "Excluded: extreme sleep", "Included"))))
  
  pre$included <- ifelse(pre$status == "Included", "Yes", "No")
  cat("Exclusion reasons:\n"); print(table(pre$status))
  
  vars <- c("age", "sex", "weekday_sleep", "weekend_sleep", "avg_sleep", "TyG", "bmi")
  tab <- CreateTableOne(vars = vars, strata = "included",
                        data = pre, test = TRUE, addOverall = TRUE)
  print(tab)
  
  out <- as.data.frame(print(tab, printToggle = FALSE, noSpaces = TRUE))
  out <- cbind(Characteristic = rownames(out), out)
  write_xlsx(list("Exclusion comparison" = out,
                  "Exclusion reasons" = as.data.frame(table(pre$status))),
             "Exclusion_comparison.xlsx")
  
} else {
  message("未找到排除前文件；改用现有 11,182 数据比较 5–13h 限制内 vs 外")
  
  raw <- as.data.frame(read_excel("原始数据.xlsx"))
  raw <- raw %>%
    mutate(
      age = 年龄,
      sex = factor(性别, levels = c(1, 2), labels = c("Male", "Female")),
      weekday_sleep = 总睡眠时长学习,
      weekend_sleep = 总睡眠时长休息,
      avg_sleep = (weekday_sleep * 5 + weekend_sleep * 2) / 7,
      TyG = log((血糖 * 18 * 甘油三酯 * 88.57) / 2),
      bmi = 体质指数,
      group = ifelse(weekday_sleep >= 5 & weekday_sleep <= 13 &
                       weekend_sleep >= 5 & weekend_sleep <= 13,
                     "Within 5-13 h", "Outside 5-13 h")
    )
  
  vars <- c("age", "sex", "weekday_sleep", "weekend_sleep", "avg_sleep", "TyG", "bmi")
  tab <- CreateTableOne(vars = vars, strata = "group",
                        data = raw, test = TRUE, addOverall = TRUE)
  print(tab)
  
  out <- as.data.frame(print(tab, printToggle = FALSE, noSpaces = TRUE))
  out <- cbind(Characteristic = rownames(out), out)
  write_xlsx(list("5-13h comparison" = out), "Exclusion_comparison.xlsx")
}
