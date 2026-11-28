# ============================================================
# 14_supplement_figure_S6_diagnostics.R
# 生成 Figure S6：Model 4 回归诊断四联图 + 数值诊断
# ============================================================
suppressMessages({
  library(readxl); library(dplyr); library(splines)
  library(car); library(lmtest); library(broom)
  library(ggplot2); library(patchwork); library(writexl)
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

m <- lm(as.formula(paste("TyG ~ average_sleep + ns(age,3) +", core)), data = cc)
cat("n =", nrow(cc), "\n")

# ---------- 数值诊断 ----------
vif_tab <- vif(m)
bp  <- bptest(m)
res <- resettest(m, power = 2:3, type = "fitted")
sh  <- shapiro.test(sample(resid(m), min(5000, length(resid(m)))))
cd  <- cooks.distance(m)
lev <- hatvalues(m)
n <- nrow(cc); p <- length(coef(m))

diag_tab <- data.frame(
  Metric = c("n", "Max VIF (GVIF^(1/(2Df)))", "Breusch-Pagan P",
             "RESET P", "Shapiro-Wilk P", "Max Cook's D",
             "n Cook's D > 4/n", "Max leverage", "n leverage > 2p/n"),
  Value = c(n,
            round(max(vif_tab[, "GVIF^(1/(2*Df))"]), 3),
            round(bp$p.value, 4), round(res$p.value, 4),
            round(sh$p.value, 4), round(max(cd), 4),
            sum(cd > 4/n), round(max(lev), 4), sum(lev > 2*p/n))
)
print(diag_tab, row.names = FALSE)
write_xlsx(list("Diagnostics" = diag_tab), "Regression_diagnostics.xlsx")

# ---------- 四联图 ----------
aug <- augment(m) %>%
  mutate(.fitted = fitted(m), .resid = resid(m),
         .std.resid = rstandard(m),
         .sqrt.std.resid = sqrt(abs(rstandard(m))),
         .cooksd = cd, .hat = lev)

blue <- "#2a78d6"; orange <- "#eb6834"; ink2 <- "#52514e"

p1 <- ggplot(aug, aes(.fitted, .resid)) +
  geom_point(alpha = 0.25, size = 0.7, colour = blue) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = ink2) +
  geom_smooth(se = FALSE, colour = orange, linewidth = 0.7) +
  labs(x = "Fitted values", y = "Residuals", title = "Residuals vs fitted") +
  theme_classic(base_size = 9)

p2 <- ggplot(aug, aes(sample = .std.resid)) +
  stat_qq(alpha = 0.3, size = 0.6, colour = blue) +
  stat_qq_line(colour = orange) +
  labs(x = "Theoretical quantiles", y = "Standardized residuals", title = "Normal Q-Q") +
  theme_classic(base_size = 9)

p3 <- ggplot(aug, aes(.fitted, .sqrt.std.resid)) +
  geom_point(alpha = 0.25, size = 0.7, colour = blue) +
  geom_smooth(se = FALSE, colour = orange, linewidth = 0.7) +
  labs(x = "Fitted values", y = "sqrt(|Standardized residuals|)", title = "Scale-location") +
  theme_classic(base_size = 9)

p4 <- ggplot(aug, aes(seq_along(.cooksd), .cooksd)) +
  geom_point(alpha = 0.3, size = 0.6, colour = blue) +
  geom_hline(yintercept = 4/n, linetype = "dashed", colour = orange) +
  labs(x = "Observation", y = "Cook's distance", title = "Cook's distance") +
  theme_classic(base_size = 9)

p <- (p1 | p2) / (p3 | p4)
ggsave("Figure_S6_diagnostics.png", p, width = 8, height = 6, dpi = 300)
ggsave("Figure_S6_diagnostics.pdf", p, width = 8, height = 6)
cat("done\n")
