# ============================================================
# 04_rcs.R（修正版）
# 3 节点 RCS：年龄线性 vs 年龄 3 df 样条
# 输出：Figure3_RCS.pdf/png；RCS_Pvalues.xlsx
# ============================================================
suppressMessages({
  library(mice); library(rms); library(splines)
  library(ggplot2); library(writexl); library(dplyr); library(tidyr)
})

setwd("C:/Users/HUAWEI/Desktop/周末补觉")
imp  <- readRDS("imp_fast.rds")
dats <- complete(imp, "all")

core_vars <- c("sex", "region", "MVPA", "passive_smoking",
               "father_edu", "mother_edu", "birth_weight")

exposures <- c(
  weekday_sleep = "Weekday sleep",
  weekend_sleep = "Weekend sleep",
  average_sleep = "Average sleep"
)

age_terms <- list(
  "Age, linear"      = "age",
  "Age, 3-df spline" = "ns(age, 3)"
)

# Rubin 合并的多参数 Wald 检验
pool_wald <- function(B, V) {
  m <- nrow(B); k <- ncol(B)
  bbar <- colMeans(B)
  Ubar <- Reduce("+", V) / m
  Bcov <- cov(B)
  Tmat <- Ubar + (1 + 1/m) * Bcov
  W <- as.numeric(t(bbar) %*% solve(Tmat) %*% bbar)
  c(W = W, df = k, p = pchisq(W, k, lower.tail = FALSE))
}

make_profile <- function(d) {
  p <- d[1, c("age", core_vars), drop = FALSE]
  for (v in c("age", core_vars)) {
    x <- d[[v]]
    if (is.numeric(x)) p[[v]] <- median(x, na.rm = TRUE)
    else {
      tb <- sort(table(x), decreasing = TRUE)
      p[[v]] <- factor(names(tb)[1], levels = levels(x))
    }
  }
  p
}

run_one <- function(v, age_term) {
  x_all <- unlist(lapply(dats, `[[`, v))
  x_all <- x_all[is.finite(x_all)]
  knots <- unname(quantile(x_all, c(.10, .50, .90)))
  ref   <- unname(median(x_all))
  grid  <- seq(unname(quantile(x_all, .05)),
               unname(quantile(x_all, .95)), length.out = 120)
  
  kt <- paste(sprintf("%.6f", knots), collapse = ", ")
  f_full <- as.formula(paste0(
    "TyG ~ rms::rcs(", v, ", c(", kt, ")) + ", age_term,
    " + ", paste(core_vars, collapse = " + ")))
  
  fits <- lapply(dats, function(d) lm(f_full, d))
  
  # 暴露项系数：rcs 的第 1 列是线性项，其余为非线性项
  cn  <- names(coef(fits[[1]]))
  idx <- grep("rcs\\(", cn)
  B   <- t(sapply(fits, function(m) coef(m)[idx]))
  V   <- lapply(fits, function(m) vcov(m)[idx, idx, drop = FALSE])
  
  p_over <- pool_wald(B, V)
  if (ncol(B) >= 2) {
    p_non <- pool_wald(B[, -1, drop = FALSE],
                       lapply(V, function(x) x[-1, -1, drop = FALSE]))
  } else {
    p_non <- c(W = NA, df = NA, p = NA)
  }
  
  prof <- make_profile(dats[[1]])
  
  curves <- lapply(seq_along(dats), function(i) {
    fit <- fits[[i]]
    nd <- prof[rep(1, length(grid)), , drop = FALSE]
    nd[[v]] <- grid
    nd_ref <- prof; nd_ref[[v]] <- ref
    
    mt <- delete.response(terms(fit))
    X  <- model.matrix(mt, data = nd)
    X0 <- model.matrix(mt, data = nd_ref)
    Xd <- sweep(X, 2, X0[1, ])
    
    b <- coef(fit); Vm <- vcov(fit)
    data.frame(x = grid,
               yhat = as.vector(Xd %*% b),
               se   = sqrt(rowSums((Xd %*% Vm) * Xd)))
  })
  
  pooled <- lapply(seq_along(grid), function(j) {
    q <- sapply(curves, function(z) z$yhat[j])
    u <- sapply(curves, function(z) z$se[j]^2)
    ps <- pool.scalar(q, u, n = nrow(dats[[1]]), k = length(coef(fits[[1]])))
    tv <- if (is.finite(ps$df)) qt(.975, ps$df) else qnorm(.975)
    data.frame(x = grid[j], yhat = ps$qbar,
               lo = ps$qbar - tv * sqrt(ps$t),
               hi = ps$qbar + tv * sqrt(ps$t))
  }) %>% bind_rows()
  
  list(p = data.frame(Overall_P = p_over["p"], Nonlinear_P = p_non["p"]),
       curve = pooled, knots = knots, ref = ref)
}

p_tab <- list(); c_tab <- list()
for (v in names(exposures)) {
  for (a in names(age_terms)) {
    cat("Running:", v, "|", a, "\n")
    r <- run_one(v, age_terms[[a]])
    p_tab[[length(p_tab)+1]] <- data.frame(
      Exposure = exposures[[v]], Age_specification = a,
      Overall_P = round(r$p$Overall_P, 4),
      Nonlinear_P = round(r$p$Nonlinear_P, 4),
      Knots = paste(sprintf("%.2f", r$knots), collapse = ", "),
      Reference = sprintf("%.2f", r$ref))
    c_tab[[length(c_tab)+1]] <- r$curve %>%
      mutate(Exposure = exposures[[v]], Age_specification = a,
             Overall_P = r$p$Overall_P, Nonlinear_P = r$p$Nonlinear_P)
  }
}
p_tab <- bind_rows(p_tab); c_tab <- bind_rows(c_tab)
print(p_tab, row.names = FALSE)
write_xlsx(list("RCS P values" = p_tab), "RCS_Pvalues.xlsx")

fmt_p <- function(p) ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
# 行标签只保留年龄设定名称；P 值放进图注
c_tab <- c_tab %>%
  mutate(
    age_label = factor(Age_specification,
                       levels = c("Age, linear", "Age, 3-df spline")),
    Exposure  = factor(Exposure, levels = exposures)
  )

p <- ggplot(c_tab, aes(x = x, y = yhat)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey45", linewidth = 0.4) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#2a78d6", alpha = 0.18, colour = NA) +
  geom_line(colour = "#2a78d6", linewidth = 0.9) +
  facet_grid(age_label ~ Exposure, scales = "free") +
  labs(x = "Sleep duration (h)", y = "Difference in TyG index (95% CI)") +
  theme_classic(base_size = 10) +
  theme(
    strip.background = element_blank(),
    strip.text.x = element_text(size = 9, face = "bold"),
    strip.text.y = element_text(size = 8, face = "bold", angle = 0),
    panel.grid.major.y = element_line(colour = "grey92", linewidth = 0.3),
    axis.line = element_line(colour = "grey35", linewidth = 0.4),
    plot.margin = margin(5, 30, 5, 5)   # 右侧留白，避免行标签被截断
  )

ggsave("Figure3_RCS.pdf", p, width = 11.5, height = 5.5)
ggsave("Figure3_RCS.png", p, width = 11.5, height = 5.5, dpi = 300)
