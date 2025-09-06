# ========== 1. 加载必要的包 ==========
library(readxl)
library(ggplot2)
library(dplyr)
library(writexl)
library(tidyr)

# ========== 2. 读入 summary_combined 数据 ==========
# 修改为你实际文件路径
trajectory_combined <- read_excel("C:/Users/wan18/Documents/Results_Analysis/CO2PM25/ASCM_results/trajectory_combined_pm25.xlsx")
att_all_combined <- read_excel("C:/Users/wan18/Documents/Results_Analysis/CO2PM25/ASCM_results/att_all_combined_pm25.xlsx")
summary_combined <- read_excel("C:/Users/wan18/Documents/Results_Analysis/CO2PM25/ASCM_results/summary_combined_pm25.xlsx")


# 确保逻辑列为 TRUE/FALSE 类型
summary_combined <- summary_combined %>%
  mutate(
    is_parallel = pretrend_pval > 0.05,
    is_significant =permutation_p< 0.1,#post_att_pval< 0.1, #permutation_p< 0.1
    is_robust = is_parallel & is_significant
  )

summary_combined <- summary_combined %>%
  mutate(
    is_parallel = as.logical(is_parallel),
    is_significant = as.logical(is_significant),
    is_robust = as.logical(is_robust)
  )


# 2. 分组统计 treated 和 placebo 的显性结果数及比例
summary_stats <- summary_combined %>%
  group_by(type) %>%
  summarise(
    total = n(),
    robust_n = sum(is_robust, na.rm = TRUE),
    robust_ratio = robust_n / total,
    robust_att_sum = sum(avg_att[is_robust], na.rm = TRUE)
  )

# 输出结果
print(summary_stats)
# ========== 3. Treated vs Placebo 的 ATT 分布直方图 ==========
ggplot(summary_combined, aes(x = avg_att, fill = type)) +
  geom_histogram(position = "identity", bins = 30, alpha = 0.6) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_fill_manual(values = c("Treated" = "#FF6F61", "Placebo" = "grey70")) +
  labs(
    title = "Distribution of Average ATT",
    x = "Average ATT",
    y = "Number of Cities"
  ) +
  theme_minimal()


# ========== 4. RMSPE vs ATT 散点图（高亮 robust 城市） ==========
ggplot(summary_combined, aes(x = rmspe_ratio, y = avg_att, color = is_robust)) +
  geom_point(size = 3, alpha = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 1, linetype = "dashed") +
  scale_color_manual(values = c("TRUE" = "red", "FALSE" = "grey50")) +
  coord_cartesian(xlim = c(0, 100)) +  # ← 限制X轴最大值，例如只展示0~100之间
  labs(
    title = "ATT vs RMSPE Ratio (Zoomed, ≤5)",
    x = "RMSPE Ratio (Post / Pre)",
    y = "Average ATT"
  ) +
  theme_minimal()


##############yichun graph left
trajectory_summary <- trajectory_combined %>%
  filter(type == "Treated") %>%
  group_by(rel_year) %>%
  summarise(
    actual_mean = mean(actual, na.rm = TRUE),
    synth_mean = mean(synth, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = c("actual_mean", "synth_mean"),
               names_to = "trajectory_type",
               values_to = "value")

ggplot(trajectory_summary, aes(x = rel_year, y = value, color = trajectory_type)) +
  geom_line(size = 1.2) +
  geom_vline(xintercept = 0, linetype = "dotted") +
  scale_x_continuous(breaks = seq(min(trajectory_summary$rel_year),
                                  max(trajectory_summary$rel_year), by = 1)) +
  labs(
    title = "Average Trajectory for Treated Cities",
    x = "Years Relative to Policy",
    y = "Demeaned log(PM2.5)",
    color = "Trajectory"
  ) +
  theme_minimal()

diff_df <- trajectory_summary %>%
  pivot_wider(names_from = trajectory_type, values_from = value) %>%
  mutate(
    att_gap = actual_mean - synth_mean
  )

# Pre-period: rel_year < 0
pre_test <- t.test(diff_df$att_gap[diff_df$rel_year < 0], mu = 0)

# Post-period: rel_year ≥ 0
post_test <- t.test(diff_df$att_gap[diff_df$rel_year >= 0], mu = 0)

# 查看结果
pre_test
post_test

##############yichun graph right
treated_only <- summary_combined %>%
  filter(type == "Treated")

ggplot(treated_only, aes(x = avg_att)) +
  geom_histogram(fill = "#FF6F61", color = "white", bins = 25) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    title = "Distribution of Average ATT (Treated Cities)",
    x = "Average ATT (log PM2.5)",
    y = "Number of Cities"
  ) +
  theme_minimal()



