# ============================================================
# 13_supplement_figures_S1_S2.R
# 生成 Figure S1（年龄-TyG 分性别）和 Figure S2（年龄-睡眠）
# 自包含：只依赖 原始数据.xlsx
# ============================================================
suppressMessages({
  library(readxl); library(dplyr); library(splines)
  library(emmeans); library(ggplot2)
})

setwd("C:/Users/HUAWEI/Desktop/周末补觉")
d <- as.data.frame(read_excel("原始数据.xlsx"))

# ---------- 1. 变量 ----------
recode_edu <- function(x) {
  x <- suppressWarnings(as.numeric(as.character(x)))
  factor(dplyr::case_when(
    x %in% 1:3 ~ "Low", x == 4 ~ "Medium", x %in% 5:8 ~ "High",
    TRUE ~ NA_character_), levels = c("Low","Medium","High"))
}

d <- d %>%
  mutate(
    age = 年龄,
    sex = factor(性别, levels = c(1, 2), labels = c("Male", "Female")),
    region = factor(省份),
    father_edu = recode_edu(父亲文化程度),
    mother_edu = recode_edu(母亲文化程度),
    passive_smoking = factor(被动吸烟),
    birth_weight = 出生体重,
    TyG = log((血糖 * 18 * 甘油三酯 * 88.57) / 2),
    weekday_sleep = 总睡眠时长学习,
    weekend_sleep = 总睡眠时长休息,
    average_sleep = (weekday_sleep * 5 + weekend_sleep * 2) / 7
  )

core_nosex <- "region + MVPA + passive_smoking + father_edu + mother_edu + birth_weight"

cc_vars <- c("TyG", "average_sleep", "weekday_sleep", "weekend_sleep",
             "age", "sex", "region", "MVPA", "passive_smoking",
             "father_edu", "mother_edu", "birth_weight")
cc <- d[complete.cases(d[, cc_vars]), ]
cat("complete-case n =", nrow(cc), "\n")

# ---------- 2. 年龄-TyG 边际均值（分性别） ----------
m_age <- lm(as.formula(paste("TyG ~ factor(age)*sex +", core_nosex)), data = cc)
em1 <- as.data.frame(confint(emmeans(m_age, ~ age | sex,
                                     weights = "proportional", rg.limit = 50000)))
d_tyg <- data.frame(age = em1$age, sex = em1$sex,
                    fit = em1$emmean, lo = em1$lower.CL, hi = em1$upper.CL)

# ---------- 3. 年龄-睡眠 边际均值 ----------
sleep_curve <- function(yvar) {
  m <- lm(as.formula(paste(yvar, "~ factor(age) + sex +", core_nosex)), data = cc)
  e <- as.data.frame(confint(emmeans(m, ~ age, weights = "proportional", rg.limit = 50000)))
  data.frame(age = e$age, fit = e$emmean, lo = e$lower.CL, hi = e$upper.CL)
}
d_sleep <- bind_rows(
  sleep_curve("average_sleep") %>% mutate(measure = "Average"),
  sleep_curve("weekday_sleep") %>% mutate(measure = "Weekday"),
  sleep_curve("weekend_sleep") %>% mutate(measure = "Weekend")
) %>% mutate(measure = factor(measure, levels = c("Average", "Weekday", "Weekend")))

# ---------- 4. 配色与主题 ----------
blue  <- "#2a78d6"; orange <- "#eb6834"; aqua <- "#1baf7a"
ink   <- "#0b0b0b"; ink2 <- "#52514e"; gridc <- "#e3e2de"

theme_clean <- theme_classic(base_size = 10) +
  theme(text = element_text(colour = ink),
        axis.text = element_text(colour = ink2),
        axis.line = element_line(colour = ink2, linewidth = 0.4),
        axis.ticks = element_line(colour = ink2, linewidth = 0.4),
        panel.grid.major.y = element_line(colour = gridc, linewidth = 0.3),
        legend.position = "top", legend.title = element_blank(),
        plot.title = element_text(face = "bold", size = 11),
        plot.subtitle = element_text(colour = ink2, size = 9),
        plot.caption = element_text(colour = ink2, size = 8.5, hjust = 0))

# ---------- 5. Figure S1 ----------
p1 <- ggplot(d_tyg, aes(x = age, y = fit, colour = sex, fill = sex)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8, stroke = 0) +
  scale_colour_manual(values = c(Male = blue, Female = orange)) +
  scale_fill_manual(values = c(Male = blue, Female = orange)) +
  scale_x_continuous(breaks = 7:17) +
  labs(x = "Age (years)", y = "Adjusted TyG index",
       title = "Fig S1. Adjusted TyG index by age and sex",
       subtitle = "Sex-specific adjusted marginal means from a model with age × sex interaction; shaded band = 95% CI",
       caption = "Adjusted for province, MVPA, passive smoking, parental education and birth weight.") +
  theme_clean

ggsave("Figure_S1_age_TyG_by_sex.png", p1, width = 6.4, height = 4.4, dpi = 300)
ggsave("Figure_S1_age_TyG_by_sex.pdf", p1, width = 6.4, height = 4.4)

# ---------- 6. Figure S2 ----------
p2 <- ggplot(d_sleep, aes(x = age, y = fit, colour = measure, fill = measure)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.12, colour = NA) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.7, stroke = 0) +
  scale_colour_manual(values = c(Average = blue, Weekday = orange, Weekend = aqua)) +
  scale_fill_manual(values = c(Average = blue, Weekday = orange, Weekend = aqua)) +
  scale_x_continuous(breaks = 7:17) +
  labs(x = "Age (years)", y = "Adjusted sleep duration (h)",
       title = "Fig S2. Adjusted sleep duration by age",
       subtitle = "Adjusted marginal means; shaded bands = 95% CI",
       caption = "Adjusted for sex, province, MVPA, passive smoking, parental education and birth weight.") +
  theme_clean

ggsave("Figure_S2_age_sleep.png", p2, width = 6.4, height = 4.4, dpi = 300)
ggsave("Figure_S2_age_sleep.pdf", p2, width = 6.4, height = 4.4)

cat("done: Figure_S1, Figure_S2\n")
