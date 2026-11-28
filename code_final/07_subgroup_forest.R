# ============================================================
# 06_subgroup_forest_split.R
# 读取 Subgroup_results.xlsx，拆成 A/B/C 三张森林图再拼接
# 输出：Figure4_Subgroup_split.pdf / .png
# ============================================================
suppressMessages({
  library(readxl); library(dplyr); library(ggplot2); library(patchwork)
})

setwd("C:/Users/HUAWEI/Desktop/周末补觉")
tab <- as.data.frame(read_excel("Subgroup_results.xlsx"))

# 统一因子顺序（自下而上：Male→Female，7-12→13-17，Normal→Obese，North→South）
lev_order <- c("Male","Female","7-12","13-17","Normal","Overweight","Obese","North","South")
tab <- tab %>%
  mutate(
    Subgroup_label = factor(Subgroup_label,
                            levels = c("Sex","Age group","BMI","Region")),
    Level = factor(Level, levels = lev_order)
  )

fmt_p <- function(p) ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))

forest_one <- function(d, title, show_y = TRUE) {
  p_sex <- d$P_interaction[d$Subgroup_label == "Sex"][1]
  p_age <- d$P_interaction[d$Subgroup_label == "Age group"][1]
  p_bmi <- d$P_interaction[d$Subgroup_label == "BMI"][1]
  p_reg <- d$P_interaction[d$Subgroup_label == "Region"][1]
  
  sub <- paste0("P interaction: Sex ", fmt_p(p_sex),
                "; Age ", fmt_p(p_age),
                "; BMI ", fmt_p(p_bmi),
                "; Region ", fmt_p(p_reg))
  
  p <- ggplot(d, aes(x = beta, y = Level)) +
    geom_vline(xintercept = 0, linetype = "dashed",
               colour = "grey45", linewidth = 0.4) +
    geom_pointrange(aes(xmin = CI_low, xmax = CI_high),
                    colour = "#2a78d6", size = 0.3, linewidth = 0.5) +
    facet_grid(Subgroup_label ~ ., scales = "free_y", space = "free_y") +
    labs(x = "β (95% CI) per 1-h increase", y = NULL,
         title = title, subtitle = sub) +
    theme_classic(base_size = 9) +
    theme(
      strip.background = element_blank(),
      strip.text.y = element_text(angle = 0, size = 8, face = "bold"),
      panel.grid.major.x = element_line(colour = "grey92", linewidth = 0.3),
      axis.line = element_line(colour = "grey35", linewidth = 0.4),
      plot.title = element_text(face = "bold", size = 10, hjust = 0),
      plot.subtitle = element_text(size = 7, colour = "grey30", hjust = 0)
    )
  
  if (!show_y) {
    p <- p + theme(
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      strip.text.y = element_blank()
    )
  }
  p
}

d_wd  <- tab %>% filter(Exposure == "Weekday sleep")
d_we  <- tab %>% filter(Exposure == "Weekend sleep")
d_avg <- tab %>% filter(Exposure == "Average sleep")

pA <- forest_one(d_wd,  "A  Weekday sleep", show_y = TRUE)
pB <- forest_one(d_we,  "B  Weekend sleep", show_y = FALSE)
pC <- forest_one(d_avg, "C  Average sleep", show_y = FALSE)

p <- pA + pB + pC + plot_layout(nrow = 1, widths = c(1.25, 1, 1))

ggsave("Figure4_Subgroup_split.pdf", p, width = 12, height = 5.8)
ggsave("Figure4_Subgroup_split.png", p, width = 12, height = 5.8, dpi = 300)
