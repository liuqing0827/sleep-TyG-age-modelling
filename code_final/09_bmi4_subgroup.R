# ============================================================
# 07_bmi4_subgroup.R
# BMI 四组亚组分析（偏瘦单独列出），三个暴露全跑
# 数据：imp_fast.rds + 原始数据.xlsx + pediatric_cutoffs.xlsx
# 输出：BMI4_subgroup_results.xlsx；Figure_S_BMI4.pdf/png
# ============================================================
suppressMessages({
  library(mice); library(dplyr); library(splines)
  library(readxl); library(writexl); library(ggplot2)
})

setwd("C:/Users/HUAWEI/Desktop/周末补觉")

imp  <- readRDS("imp_fast.rds")
dats <- complete(imp, "all")
raw  <- as.data.frame(read_excel("原始数据.xlsx"))
cut  <- as.data.frame(read_excel("pediatric_cutoffs.xlsx", sheet = "BMI"))

# ---------- 1. BMI 四组 ----------
bmi_info <- raw %>%
  transmute(
    id = as.character(个人编码),
    sex_chr = ifelse(性别 == 1, "Male", "Female"),
    age = 年龄,
    bmi = 体质指数
  ) %>%
  left_join(cut, by = c("sex_chr" = "sex", "age" = "age")) %>%
  mutate(
    bmi4 = case_when(
      bmi <  bmi_lower_cut      ~ "Underweight",
      bmi <  bmi_overweight_cut ~ "Normal",
      bmi <  bmi_obesity_cut    ~ "Overweight",
      TRUE                      ~ "Obese"
    )
  )

# ---------- 2. 加进插补集；Normal 作为交互模型参照 ----------
dats <- lapply(dats, function(d) {
  d$id <- as.character(d$id)
  d <- left_join(d, bmi_info[, c("id", "bmi4")], by = "id")
  d$bmi4 <- factor(d$bmi4,
                   levels = c("Normal", "Underweight", "Overweight", "Obese"))
  d
})

core <- c("sex", "region", "MVPA", "passive_smoking",
          "father_edu", "mother_edu", "birth_weight")

# ---------- 3. Rubin 合并 Wald ----------
pool_wald <- function(B, V) {
  m <- nrow(B); k <- ncol(B)
  bbar <- colMeans(B)
  Ubar <- Reduce("+", V) / m
  Bcov <- cov(B)
  Tmat <- Ubar + (1 + 1/m) * Bcov
  W <- as.numeric(t(bbar) %*% solve(Tmat) %*% bbar)
  c(W = W, df = k, p = pchisq(W, k, lower.tail = FALSE))
}

# ---------- 4. 单个暴露的 BMI 四组分析 ----------
run_bmi4 <- function(v) {
  # 交互 P：sleep × bmi4（3 个交互项，Normal 为参照）
  f1 <- as.formula(paste0("TyG ~ ", v, "*bmi4 + ns(age,3) + ",
                          paste(core, collapse = " + ")))
  fits <- lapply(dats, function(d) lm(f1, d))
  cn <- names(coef(fits[[1]]))
  idx <- grep(paste0("^", v, ":bmi4"), cn)
  B <- do.call(rbind, lapply(fits, function(m) coef(m)[idx]))
  V <- lapply(fits, function(m) vcov(m)[idx, idx, drop = FALSE])
  p_int <- pool_wald(B, V)["p"]
  
  # 各层估计
  levs <- c("Underweight", "Normal", "Overweight", "Obese")
  res <- lapply(levs, function(lv) {
    sub <- lapply(dats, function(d) d[d$bmi4 == lv, ])
    f <- as.formula(paste0("TyG ~ ", v, " + ns(age,3) + ",
                           paste(core, collapse = " + ")))
    s <- summary(pool(as.mira(lapply(sub, function(d) lm(f, d)))),
                 conf.int = TRUE)
    r <- s[s$term == v, ]
    data.frame(BMI_category = lv, n = nrow(sub[[1]]),
               beta = r$estimate, CI_low = r$conf.low,
               CI_high = r$conf.high, P = r$p.value,
               P_interaction = p_int)
  })
  bind_rows(res)
}

# ---------- 5. 三个暴露 ----------
exposures <- c(weekday_sleep = "Weekday sleep",
               weekend_sleep = "Weekend sleep",
               average_sleep = "Average sleep")

all_res <- list()
for (v in names(exposures)) {
  cat("Running BMI4:", v, "\n")
  r <- run_bmi4(v)
  r$Exposure <- exposures[[v]]
  all_res[[length(all_res) + 1]] <- r
}

tab <- bind_rows(all_res) %>%
  mutate(across(c(beta, CI_low, CI_high, P, P_interaction), ~ round(.x, 4))) %>%
  select(Exposure, BMI_category, n, beta, CI_low, CI_high, P, P_interaction)

print(tab, row.names = FALSE)
write_xlsx(list("BMI4 subgroup" = tab), "BMI4_subgroup_results.xlsx")

# ---------- 6. 森林图 ----------
fmt_p <- function(p) ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
plot_df <- tab %>%
  mutate(
    Exposure = factor(Exposure, levels = exposures),
    BMI_category = factor(BMI_category,
                          levels = rev(c("Underweight", "Normal",
                                         "Overweight", "Obese")))
  )

p <- ggplot(plot_df, aes(x = beta, y = BMI_category)) +
  geom_vline(xintercept = 0, linetype = "dashed",
             colour = "grey45", linewidth = 0.4) +
  geom_pointrange(aes(xmin = CI_low, xmax = CI_high),
                  colour = "#2a78d6", size = 0.3, linewidth = 0.5) +
  facet_wrap(~ Exposure, nrow = 1, scales = "free_x") +
  labs(x = "β (95% CI) per 1-h increase", y = NULL,
       title = "BMI subgroup analysis with underweight as a separate category") +
  theme_classic(base_size = 9) +
  theme(strip.background = element_blank(),
        strip.text = element_text(size = 9, face = "bold"),
        panel.grid.major.x = element_line(colour = "grey92", linewidth = 0.3),
        axis.line = element_line(colour = "grey35", linewidth = 0.4),
        plot.title = element_text(face = "bold", size = 10))

ggsave("Figure_S_BMI4.pdf", p, width = 9, height = 3.8)
ggsave("Figure_S_BMI4.png", p, width = 9, height = 3.8, dpi = 300)
