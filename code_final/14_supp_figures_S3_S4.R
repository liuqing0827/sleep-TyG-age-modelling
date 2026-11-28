# ============================================================
# 14_supp_figures_S3_S4.R
# Figure S3：固定 8–10 h vs 年龄推荐分类
# Figure S4：DAG
# 输出：Figure_S3_sleep_classification.png/pdf；Figure_S4_DAG.png/pdf
# ============================================================
suppressMessages({
  library(readxl); library(dplyr); library(tidyr); library(ggplot2)
})

setwd("C:/Users/HUAWEI/Desktop/周末补觉")
raw <- as.data.frame(read_excel("原始数据.xlsx"))

blue  <- "#2a78d6"; orange <- "#eb6834"; aqua <- "#1baf7a"
ink   <- "#0b0b0b"; ink2 <- "#52514e"; gridc <- "#e3e2de"

theme_clean <- theme_classic(base_size = 10) +
  theme(text = element_text(colour = ink),
        axis.text = element_text(colour = ink2),
        axis.line = element_line(colour = ink2, linewidth = 0.4),
        axis.ticks = element_line(colour = ink2, linewidth = 0.4),
        panel.grid.major.y = element_line(colour = gridc, linewidth = 0.3),
        panel.grid.major.x = element_blank(),
        legend.position = "top", legend.title = element_blank(),
        plot.title = element_text(face = "bold", size = 11),
        plot.subtitle = element_text(colour = ink2, size = 9),
        plot.caption = element_text(colour = ink2, size = 8.5, hjust = 0))

# ============================================================
# Figure S3
# ============================================================
raw <- raw %>%
  mutate(
    average_sleep = (总睡眠时长学习 * 5 + 总睡眠时长休息 * 2) / 7,
    current = cut(average_sleep, c(-Inf, 8, 10, Inf),
                  labels = c("Insufficient", "Adequate", "Excessive"),
                  right = TRUE),
    rec_low  = ifelse(年龄 <= 12, 9, 8),
    rec_high = ifelse(年龄 <= 12, 12, 10),
    ageapp = ifelse(average_sleep < rec_low, "Below",
             ifelse(average_sleep > rec_high, "Above", "Within"))
  )

d4 <- raw %>%
  select(年龄, current, ageapp) %>%
  pivot_longer(-年龄, names_to = "scheme", values_to = "cat") %>%
  count(年龄, scheme, cat) %>%
  group_by(年龄, scheme) %>%
  mutate(pct = 100 * n / sum(n)) %>%
  ungroup() %>%
  mutate(
    scheme = factor(scheme, levels = c("current", "ageapp"),
                    labels = c("Fixed 8-10 h cutoff (current)",
                               "Age-specific recommendation (AASM)")),
    cat2 = recode(cat,
                  Insufficient = "Insufficient / below",
                  Below        = "Insufficient / below",
                  Adequate     = "Adequate / within",
                  Within       = "Adequate / within",
                  Excessive    = "Excessive / above",
                  Above        = "Excessive / above"),
    cat2 = factor(cat2, levels = c("Insufficient / below",
                                   "Adequate / within",
                                   "Excessive / above"))
  )

p3 <- ggplot(d4, aes(x = factor(年龄), y = pct, fill = cat2)) +
  geom_col(width = 0.78, colour = "white", linewidth = 0.4) +
  facet_wrap(~ scheme, ncol = 1) +
  scale_fill_manual(values = c("Insufficient / below" = orange,
                               "Adequate / within" = blue,
                               "Excessive / above" = aqua)) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, 100.1)) +
  labs(x = "Age (years)", y = "Participants (%)",
       title = "Fig S3. Sleep classification under fixed versus age-specific cutoffs",
       subtitle = "Fixed 8-10 h rule labels most 7-12-year-olds as 'excessive'; age-specific rule does not",
       caption = "Age-specific recommendation: 9-12 h for 6-12 years; 8-10 h for 13-18 years.") +
  theme_clean

ggsave("Figure_S3_sleep_classification.png", p3, width = 7.2, height = 6.4, dpi = 300)
ggsave("Figure_S3_sleep_classification.pdf", p3, width = 7.2, height = 6.4)

# ============================================================
# Figure S4（DAG）
# ============================================================
nodes <- data.frame(
  name = c("Age & sex", "SES & province", "Lifestyle\n(MVPA, diet, screen)",
           "Birth weight", "Sleep quality\n(snoring, onset)", "Sleep duration",
           "Adiposity\n(BMI, waist)", "TyG index"),
  x = c(-1.0, -1.0, 0.2, 0.0, 2.3, 2.8, 4.3, 5.7),
  y = c(1.3, -1.0, 2.5, -2.1, 2.3, 0.4, 1.9, 0.4)
)

edges <- data.frame(
  from = c("Age & sex", "Age & sex", "Age & sex",
           "SES & province", "SES & province", "SES & province",
           "Lifestyle\n(MVPA, diet, screen)", "Lifestyle\n(MVPA, diet, screen)",
           "Lifestyle\n(MVPA, diet, screen)",
           "Birth weight",
           "Sleep quality\n(snoring, onset)", "Sleep quality\n(snoring, onset)",
           "Sleep duration", "Sleep duration",
           "Adiposity\n(BMI, waist)"),
  to = c("Sleep duration", "TyG index", "Adiposity\n(BMI, waist)",
         "Sleep duration", "Adiposity\n(BMI, waist)", "TyG index",
         "Sleep duration", "Adiposity\n(BMI, waist)", "TyG index",
         "Adiposity\n(BMI, waist)",
         "Sleep duration", "TyG index",
         "TyG index", "Adiposity\n(BMI, waist)",
         "TyG index")
)

edges <- merge(edges, nodes, by.x = "from", by.y = "name") %>%
  rename(x = x, y = y) %>%
  merge(nodes, by.x = "to", by.y = "name", suffixes = c("", "_to")) %>%
  rename(xend = x_to, yend = y_to)

p4 <- ggplot() +
  geom_curve(data = edges,
             aes(x = x, y = y, xend = xend, yend = yend),
             curvature = 0.07, colour = "#6f6e69", linewidth = 0.35,
             arrow = grid::arrow(length = grid::unit(1.7, "mm"), type = "closed")) +
  geom_label(data = nodes, aes(x = x, y = y, label = name),
             fill = "white", colour = ink, label.size = 0.3, size = 2.7,
             label.r = grid::unit(3, "pt"), lineheight = 0.95) +
  coord_cartesian(xlim = c(-2.0, 6.8), ylim = c(-2.6, 3.0), clip = "off") +
  labs(title = "Fig S4. Assumed causal structure (DAG)",
       subtitle = "Primary model: age/sex, SES/province, lifestyle and birth weight. Sleep quality and adiposity enter sensitivity models.",
       caption = "Adiposity lies on a confounder-mediator pathway; BMI- and waist-adjusted models are therefore reported as sensitivity analyses.") +
  theme_void(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 11, hjust = 0),
        plot.subtitle = element_text(colour = ink2, size = 9, hjust = 0),
        plot.caption = element_text(colour = ink2, size = 8.5, hjust = 0),
        plot.background = element_rect(fill = "white", colour = NA),
        plot.margin = margin(8, 14, 8, 8))

ggsave("Figure_S4_DAG.png", p4, width = 8.0, height = 4.8, dpi = 300)
ggsave("Figure_S4_DAG.pdf", p4, width = 8.0, height = 4.8)

cat("done: Figure S3, Figure S4\n")
