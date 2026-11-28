# ============================================================
# 11_interaction_ci.R
# 亚组交互系数 + 95% CI + 联合 P + Bonferroni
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

# BMI 三组（偏瘦并入正常）
bmi_info <- raw %>%
  transmute(id = as.character(个人编码),
            sex_chr = ifelse(性别 == 1, "Male", "Female"),
            age = 年龄, bmi = 体质指数) %>%
  left_join(cut, by = c("sex_chr" = "sex", "age" = "age")) %>%
  mutate(bmi3 = case_when(
    bmi < bmi_overweight_cut ~ "Normal",   # 含偏瘦
    bmi < bmi_obesity_cut    ~ "Overweight",
    TRUE                     ~ "Obese"
  ))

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

core_nosex <- c("region", "MVPA", "passive_smoking",
                "father_edu", "mother_edu", "birth_weight")
core_noreg <- c("sex", "MVPA", "passive_smoking",
                "father_edu", "mother_edu", "birth_weight")
core_full  <- c("sex", "region", "MVPA", "passive_smoking",
                "father_edu", "mother_edu", "birth_weight")

pool_wald <- function(B, V) {
  m <- nrow(B); k <- ncol(B)
  bbar <- colMeans(B)
  Ubar <- Reduce("+", V) / m
  Bcov <- cov(B)
  Tmat <- Ubar + (1 + 1/m) * Bcov
  W <- as.numeric(t(bbar) %*% solve(Tmat) %*% bbar)
  c(W = W, df = k, p = pchisq(W, k, lower.tail = FALSE))
}

run_int <- function(v, subvar, m1_form, core_sub) {
  fits <- lapply(dats, function(d) lm(as.formula(m1_form), d))
  cn <- names(coef(fits[[1]]))
  idx <- grep(paste0("^", v, ":"), cn)
  B <- do.call(rbind, lapply(fits, function(m) coef(m)[idx]))
  V <- lapply(fits, function(m) vcov(m)[idx, idx, drop = FALSE])
  p_joint <- pool_wald(B, V)["p"]
  
  s <- summary(pool(as.mira(fits)), conf.int = TRUE)
  r <- s[grepl(paste0("^", v, ":"), s$term), ]
  data.frame(
    Contrast = r$term,
    beta = r$estimate,
    CI_low = r$conf.low,
    CI_high = r$conf.high,
    P = r$p.value,
    P_joint = p_joint
  )
}

exposures <- c(weekday_sleep = "Weekday sleep",
               weekend_sleep = "Weekend sleep",
               average_sleep = "Average sleep")

res <- list()
for (v in names(exposures)) {
  expo <- exposures[[v]]
  
  r <- run_int(
    v, "sex",
    paste0("TyG ~ ", v, "*sex + ns(age,3)*sex + ",
           paste(core_nosex, collapse = " + ")),
    core_nosex)
  r$Exposure <- expo; r$Subgroup <- "Sex"
  res[[length(res) + 1]] <- r
  
  r <- run_int(
    v, "agegrp",
    paste0("TyG ~ ", v, " + ", v, ":agegrp + ns(age,3) + ",
           paste(core_full, collapse = " + ")),
    core_full)
  r$Exposure <- expo; r$Subgroup <- "Age group"
  res[[length(res) + 1]] <- r
  
  r <- run_int(
    v, "bmi3",
    paste0("TyG ~ ", v, "*bmi3 + ns(age,3) + ",
           paste(core_full, collapse = " + ")),
    core_full)
  r$Exposure <- expo; r$Subgroup <- "BMI"
  res[[length(res) + 1]] <- r
  
  r <- run_int(
    v, "region2",
    paste0("TyG ~ ", v, "*region2 + ns(age,3) + ",
           paste(core_noreg, collapse = " + ")),
    core_noreg)
  r$Exposure <- expo; r$Subgroup <- "Region"
  res[[length(res) + 1]] <- r
}

tab <- bind_rows(res) %>%
  select(Exposure, Subgroup, Contrast, beta, CI_low, CI_high, P, P_joint) %>%
  mutate(
    P_Bonferroni = pmin(1, P_joint * 12),
    across(c(beta, CI_low, CI_high, P, P_joint, P_Bonferroni), ~ round(.x, 4))
  )


print(tab, row.names = FALSE)
write_xlsx(list("Interaction estimates" = tab), "Interaction_estimates.xlsx")
