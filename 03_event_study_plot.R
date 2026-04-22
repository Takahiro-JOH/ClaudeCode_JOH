# ============================================================
# 03_event_study_plot.R
# イベントスタディプロット作成
#
# 出力:
#   event_study_cs.png   — Callaway & Sant'Anna (2021)
#   event_study_sa.png   — Sun & Abraham (2021)
#   event_study_both.png — 2手法の比較プロット
# ============================================================

library(did)
library(fixest)
library(ggplot2)
library(dplyr)

# ---- 共通テーマ ------------------------------------------------
theme_event <- theme_bw(base_size = 13) +
  theme(
    panel.grid.minor  = element_blank(),
    plot.title        = element_text(face = "bold"),
    legend.position   = "bottom"
  )

# ----------------------------------------------------------------
# 1. Callaway & Sant'Anna (2021) プロット
# ----------------------------------------------------------------
cs_dynamic <- readRDS("cs_dynamic_result.rds")

cs_df <- data.frame(
  event_time = cs_dynamic$egt,
  att        = cs_dynamic$att.egt,
  se         = cs_dynamic$se.egt
) %>%
  mutate(
    ci_lo = att - 1.96 * se,
    ci_hi = att + 1.96 * se
  )

# 真の効果の理論値（比較用）
true_att <- function(et) ifelse(et < 0, 0, 1.0 + 0.5 * et)
cs_df$true_att <- true_att(cs_df$event_time)

p_cs <- ggplot(cs_df, aes(x = event_time, y = att)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "grey50") +
  geom_ribbon(aes(ymin = ci_lo, ymax = ci_hi),
              fill = "#4E79A7", alpha = 0.2) +
  geom_line(color = "#4E79A7", linewidth = 0.8) +
  geom_point(color = "#4E79A7", size = 2.5) +
  geom_line(aes(y = true_att), color = "tomato",
            linetype = "dashed", linewidth = 0.8) +
  annotate("text", x = max(cs_df$event_time) - 0.3,
           y = max(cs_df$true_att) + 0.15,
           label = "真の効果", color = "tomato", size = 3.5) +
  scale_x_continuous(breaks = cs_df$event_time) +
  labs(
    title    = "イベントスタディ: Callaway & Sant'Anna (2021)",
    subtitle = "動的ATT推定値（95% CI）と真の処置効果（赤破線）",
    x        = "処置からの相対期間 (Event Time)",
    y        = "ATT推定値"
  ) +
  theme_event

ggsave("event_study_cs.png", p_cs, width = 8, height = 5, dpi = 150)
cat("event_study_cs.png を保存しました\n")


# ----------------------------------------------------------------
# 2. Sun & Abraham (2021) プロット
# ----------------------------------------------------------------
sa_result <- readRDS("sa_result.rds")

# cohort::G:period::T の形式から cohort(G) と period(T) を両方抽出し
# event_time = T - G を計算。同じ event_time の複数コホートは平均で集計
sa_coef <- broom::tidy(sa_result, conf.int = TRUE) %>%
  filter(grepl("^cohort::", term)) %>%
  mutate(
    cohort_val = as.numeric(sub("cohort::(\\d+):period::.*", "\\1", term)),
    period_val = as.numeric(sub(".*:period::(-?\\d+)$",      "\\1", term)),
    event_time = period_val - cohort_val
  ) %>%
  filter(!is.na(event_time)) %>%
  group_by(event_time) %>%
  summarise(
    att   = mean(estimate),
    se    = sqrt(sum(std.error^2)) / n(),
    .groups = "drop"
  ) %>%
  mutate(
    ci_lo = att - 1.96 * se,
    ci_hi = att + 1.96 * se
  ) %>%
  arrange(event_time)

sa_df <- sa_coef %>%
  select(event_time, att, ci_lo, ci_hi) %>%
  mutate(true_att = true_att(event_time))

p_sa <- ggplot(sa_df, aes(x = event_time, y = att)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "grey50") +
  geom_ribbon(aes(ymin = ci_lo, ymax = ci_hi),
              fill = "#F28E2B", alpha = 0.2) +
  geom_line(color = "#F28E2B", linewidth = 0.8) +
  geom_point(color = "#F28E2B", size = 2.5) +
  geom_line(aes(y = true_att), color = "tomato",
            linetype = "dashed", linewidth = 0.8) +
  scale_x_continuous(breaks = sa_df$event_time) +
  labs(
    title    = "イベントスタディ: Sun & Abraham (2021)",
    subtitle = "動的ATT推定値（95% CI）と真の処置効果（赤破線）",
    x        = "処置からの相対期間 (Event Time)",
    y        = "ATT推定値"
  ) +
  theme_event

ggsave("event_study_sa.png", p_sa, width = 8, height = 5, dpi = 150)
cat("event_study_sa.png を保存しました\n")


# ----------------------------------------------------------------
# 3. 2手法の比較プロット
# ----------------------------------------------------------------
cs_df_cmp <- cs_df %>%
  select(event_time, att, ci_lo, ci_hi, true_att) %>%
  mutate(method = "Callaway & Sant'Anna")

sa_df_cmp <- sa_df %>%
  select(event_time, att, ci_lo, ci_hi, true_att) %>%
  mutate(method = "Sun & Abraham")

cmp_df <- bind_rows(cs_df_cmp, sa_df_cmp)

colors <- c("Callaway & Sant'Anna" = "#4E79A7",
            "Sun & Abraham"        = "#F28E2B")

p_both <- ggplot(cmp_df, aes(x = event_time, y = att,
                              color = method, fill = method)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_vline(xintercept = -0.5, linetype = "dotted", color = "grey50") +
  geom_ribbon(aes(ymin = ci_lo, ymax = ci_hi),
              alpha = 0.15, color = NA) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.2,
             position = position_dodge(width = 0.1)) +
  geom_line(aes(x = event_time, y = true_att), color = "tomato",
            linetype = "dashed", linewidth = 0.8,
            inherit.aes = FALSE,
            data = distinct(cmp_df, event_time, true_att)) +
  scale_color_manual(values = colors) +
  scale_fill_manual(values = colors) +
  scale_x_continuous(breaks = unique(cmp_df$event_time)) +
  labs(
    title    = "イベントスタディ比較: CS(2021) vs SA(2021)",
    subtitle = "赤破線 = 真の処置効果 | 帯 = 95% CI",
    x        = "処置からの相対期間 (Event Time)",
    y        = "ATT推定値",
    color    = "推定手法",
    fill     = "推定手法"
  ) +
  theme_event

ggsave("event_study_both.png", p_both, width = 9, height = 5.5, dpi = 150)
cat("event_study_both.png を保存しました\n")

cat("\n=== 全プロット出力完了 ===\n")
