# ============================================================
# 06_subgroup_models.R
# 亚组分析模型：生成 Subgroup_results.xlsx（供 07 画森林图）
# 数据：imp_fast.rds（由 01_impute.R 生成）
# 输出：Subgroup_results.xlsx
# ============================================================
suppressMessages({
  library(mice); library(dplyr); library(splines)
  library(readxl); library(writexl)
})

setwd("C:/Users/HUAWEI/Desktop/周末补觉")
imp  <- readRDS("imp_fast.rds")
dats <- complete(imp, "all")
raw  <- as.data.frame(read_excel("原始数据.xlsx"))
cut  <- as.data.frame(read_excel("pediatric_cutoffs.xlsx", sheet = "BMI"))

# ---------- 1. BMI 三组（偏瘦并入正常） ----------
bmi_info <- raw %>%
  transmute(
    id = as.character(个人编码),
    sex_chr = ifelse(性别 == 1, "Male", "Female"),
    age = 年龄,
    bmi = 体质指数
  ) %>%
  left_join(cut, by = c("sex_chr" = "sex", "age" = "age")) %>%
  mutate(
    bmi3 = case_when(
      bmi <  bmi_overweight_cut ~ "Normal",
      bmi <  bmi_obesity_cut    ~ "Overweight",
      TRUE                      ~ "Obese"
    )
  )

# ---------- 2. 亚组变量 ----------
dats <- lapply(dats, function(d) {
  d$id <- as.character(d$id)
  d <- left_join(d, bmi_info[, c("id", "bmi3")], by = "id")
  d$sex     <- factor(d$sex, levels = c("Male", "Female"))
  d$agegrp  <- factor(ifelse(d$age <= 12, "7-12", "13-17"),
                      levels = c("7-12", "13-17"))
  d$region2 <- factor(ifelse(as.character(d$region) %in% c("15", "37"),
                             "North", "South"),
                      levels = c("North", "South"))
  d$bmi3 <- factor(d$bmi3, levels = c("Normal", "Overweight", "Obese"))
  d
})

# ---------- 3. 协变量集合 ----------
core_nosex <- c("region", "MVPA", "passive_smoking",
                "father_edu", "mother_edu", "birth_weight")
core_noreg <- c("sex", "MVPA", "passive_smoking",
                "father_edu", "mother_edu", "birth_weight")
core_full  <- c("sex", "region", "MVPA", "passive_smoking",
                "father_edu", "mother_edu", "birth_weight")

# ---------- 4. Rubin 合并 Wald ----------
pool_wald <- function(B, V) {
  m <- nrow(B); k <- ncol(B)
  bbar <- colMeans(B)
  Ubar <- Reduce("+", V) / m
  Bcov <- cov(B)
  Tmat <- Ubar + (1 + 1/m) * Bcov
  W <- as.numeric(t(bbar) %*% solve(Tmat) %*% bbar)
  c(W = W, df = k, p = pchisq(W, k, lower.tail = FALSE))
}

# ---------- 5. 单个暴露的亚组分析 ----------
run_subgroup <- function(v, subvar, levels_sub, core_sub,
                         interaction = c("standard", "sex")) {
  interaction <- match.arg(interaction)

  if (interaction == "sex") {
    m0 <- paste0("TyG ~ ", v, " + ns(age,3)*sex + ",
                 paste(core_nosex, collapse = " + "))
    m1 <- paste0("TyG ~ ", v, "*sex + ns(age,3)*sex + ",
                 paste(core_nosex, collapse = " + "))
  } else if (subvar == "agegrp") {
    m0 <- paste0("TyG ~ ", v, " + ns(age,3) + ",
                 paste(core_full, collapse = " + "))
    m1 <- paste0("TyG ~ ", v, " + ", v, ":agegrp + ns(age,3) + ",
                 paste(core_full, collapse = " + "))
  } else {
    m0 <- paste0("TyG ~ ", v, " + ns(age,3) + ", subvar, " + ",
                 paste(core_sub, collapse = " + "))
    m1 <- paste0("TyG ~ ", v, "*", subvar, " + ns(age,3) + ",
                 paste(core_sub, collapse = " + "))
  }

  fits <- lapply(dats, function(d) lm(as.formula(m1), d))
  cn  <- names(coef(fits[[1]]))
  idx <- grep(paste0("^", v, ":"), cn)
  if (length(idx) == 0) stop("No interaction term for ", v, " x ", subvar)
  B <- do.call(rbind, lapply(fits, function(m) coef(m)[idx]))
  V <- lapply(fits, function(m) vcov(m)[idx, idx, drop = FALSE])
  p_int <- pool_wald(B, V)["p"]

  lev_res <- lapply(levels_sub, function(lv) {
    sub <- lapply(dats, function(d) d[d[[subvar]] == lv, ])
    f <- as.formula(paste0("TyG ~ ", v, " + ns(age,3) + ",
                           paste(core_sub, collapse = " + ")))
    s <- summary(pool(as.mira(lapply(sub, function(d) lm(f, d)))),
                 conf.int = TRUE)
    r <- s[s$term == v, ]
    data.frame(Subgroup = subvar, Level = lv, n = nrow(sub[[1]]),
               beta = r$estimate, CI_low = r$conf.low,
               CI_high = r$conf.high, P = r$p.value,
               P_interaction = p_int)
  })
  bind_rows(lev_res)
}

# ---------- 6. 主循环 ----------
exposures <- c(weekday_sleep = "Weekday sleep",
               weekend_sleep = "Weekend sleep",
               average_sleep = "Average sleep")

sub_defs <- list(
  list(var = "sex",     levels = c("Male", "Female"),
       core = core_nosex, type = "sex",      label = "Sex"),
  list(var = "agegrp",  levels = c("7-12", "13-17"),
       core = core_full,  type = "standard", label = "Age group"),
  list(var = "bmi3",    levels = c("Normal", "Overweight", "Obese"),
       core = core_full,  type = "standard", label = "BMI"),
  list(var = "region2", levels = c("North", "South"),
       core = core_noreg, type = "standard", label = "Region")
)

all_res <- list()
for (v in names(exposures)) {
  for (s in sub_defs) {
    cat("Running:", v, "|", s$label, "\n")
    r <- run_subgroup(v, s$var, s$levels, s$core, s$type)
    r$Exposure <- exposures[[v]]
    r$Subgroup_label <- s$label
    all_res[[length(all_res) + 1]] <- r
  }
}

tab <- bind_rows(all_res) %>%
  mutate(across(c(beta, CI_low, CI_high, P, P_interaction), ~ round(.x, 4)))

print(tab, row.names = FALSE)
write_xlsx(list("Subgroup results" = tab), "Subgroup_results.xlsx")
cat("\nwritten: Subgroup_results.xlsx\n")
