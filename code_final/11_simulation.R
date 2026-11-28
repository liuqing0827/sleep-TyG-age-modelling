# ============================================================
# 13_supplement_figure_S5_simulation.R
# 生成 Figure S5：真实效应=0 时，线性 vs 样条年龄的系数分布
# ============================================================
suppressMessages({
  library(readxl); library(dplyr); library(splines); library(ggplot2)
})

setwd("C:/Users/HUAWEI/Desktop/周末补觉")
d <- as.data.frame(read_excel("原始数据.xlsx"))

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

core <- "sex + region + MVPA + passive_smoking + father_edu + mother_edu + birth_weight"
cc_vars <- c("TyG", "average_sleep", "age", "sex", "region", "MVPA",
             "passive_smoking", "father_edu", "mother_edu", "birth_weight")
cc <- d[complete.cases(d[, cc_vars]), ]

# 无睡眠的结局模型：保留年龄-TyG 和协变量效应
m0 <- lm(as.formula(paste("TyG ~ ns(age,3) +", core)), data = cc)
fitted0 <- fitted(m0); sigma <- summary(m0)$sigma; n <- nrow(cc)
cat("n =", n, " sigma =", round(sigma, 4), "\n")

set.seed(20261124)
B <- 1000
res <- matrix(NA_real_, B, 6)
colnames(res) <- c("b_lin","se_lin","b_sp","se_sp","b_dum","se_dum")

for (i in 1:B) {
  cc$y <- fitted0 + rnorm(n, 0, sigma)     # 真实睡眠效应 = 0
  mL <- lm(y ~ average_sleep + age + sex + region + MVPA + passive_smoking +
             father_edu + mother_edu + birth_weight, data = cc)
  mS <- lm(y ~ average_sleep + ns(age,3) + sex + region + MVPA + passive_smoking +
             father_edu + mother_edu + birth_weight, data = cc)
  mD <- lm(y ~ average_sleep + factor(age) + sex + region + MVPA + passive_smoking +
             father_edu + mother_edu + birth_weight, data = cc)
  res[i, ] <- c(coef(mL)["average_sleep"], sqrt(vcov(mL)["average_sleep","average_sleep"]),
                coef(mS)["average_sleep"], sqrt(vcov(mS)["average_sleep","average_sleep"]),
                coef(mD)["average_sleep"], sqrt(vcov(mD)["average_sleep","average_sleep"]))
}

summ <- function(b, se, lab) {
  cat(sprintf("%-12s mean=%+.4f 2.5%%=%+.4f 97.5%%=%+.4f false-positive=%.3f\n",
              lab, mean(b), quantile(b,.025), quantile(b,.975),
              mean(2*pnorm(-abs(b/se)) < .05)))
}
summ(res[,"b_lin"], res[,"se_lin"], "Linear age")
summ(res[,"b_sp"],  res[,"se_sp"],  "Spline age")
summ(res[,"b_dum"], res[,"se_dum"], "Age dummy")
saveRDS(res, "simulation_results.rds")

# ---------- 画图 ----------
library(tidyr)
blue  <- "#2a78d6"; orange <- "#eb6834"; ink <- "#0b0b0b"; ink2 <- "#52514e"

plot_df <- as.data.frame(res) %>%
  transmute(`Linear age` = b_lin, `Spline age` = b_sp) %>%
  pivot_longer(everything(), names_to = "spec", values_to = "beta") %>%
  mutate(spec = factor(spec, levels = c("Linear age", "Spline age")))

p <- ggplot(plot_df, aes(x = beta, fill = spec, colour = spec)) +
  geom_histogram(aes(y = after_stat(density)), bins = 60, alpha = 0.35,
                 position = "identity", linewidth = 0.2) +
  geom_density(linewidth = 0.9) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = ink2, linewidth = 0.45) +
  annotate("label", x = 0.001, y = 97, label = "True effect = 0",
           hjust = 0, size = 3.0, colour = ink2, fill = "white", label.size = 0.15) +
  annotate("label", x = 0.041, y = 97,
           label = "Linear age: mean +0.017\n78.4% false positive",
           hjust = 1, size = 3.0, colour = orange, fill = "white", label.size = 0.15) +
  annotate("label", x = -0.031, y = 97,
           label = "Spline age: mean 0.000\n3.6% false positive",
           hjust = 0, size = 3.0, colour = blue, fill = "white", label.size = 0.15) +
  scale_fill_manual(values = c(`Linear age` = orange, `Spline age` = blue)) +
  scale_colour_manual(values = c(`Linear age` = orange, `Spline age` = blue)) +
  scale_x_continuous(limits = c(-0.035, 0.045), breaks = seq(-0.02, 0.04, 0.02)) +
  scale_y_continuous(limits = c(0, 110), expand = c(0, 0)) +
  labs(x = expression(paste("Estimated sleep coefficient (", beta, " per hour)")),
       y = "Density",
       title = "Fig S5. Simulation: true null recovered only with flexible age modelling",
       subtitle = "1,000 simulated datasets with no sleep effect, preserving observed age-sleep and age-TyG structure",
       caption = "Linear age: mean beta +0.017, 95% interval +0.005 to +0.028, false-positive 78.4%. Spline age: mean 0.000, 95% interval -0.012 to +0.012, false-positive 3.6%.") +
  theme_classic(base_size = 11) +
  theme(text = element_text(colour = ink),
        axis.text = element_text(colour = ink2),
        axis.line = element_line(colour = ink2, linewidth = 0.4),
        axis.ticks = element_line(colour = ink2, linewidth = 0.4),
        panel.grid.major.y = element_line(colour = "#e3e2de", linewidth = 0.3),
        legend.position = "top", legend.title = element_blank(),
        plot.title = element_text(face = "bold", size = 11),
        plot.subtitle = element_text(colour = ink2, size = 9),
        plot.caption = element_text(colour = ink2, size = 8.2, hjust = 0))

ggsave("Figure_S5_simulation.png", p, width = 7.4, height = 4.8, dpi = 300)
ggsave("Figure_S5_simulation.pdf", p, width = 7.4, height = 4.8)
cat("done\n")
