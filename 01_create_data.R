# ============================================================
# 01_create_data.R
# Staggered DiD: サンプルデータ生成
#
# 設定:
#   - 100ユニット（企業・自治体等を想定）× 10期間のパネルデータ
#   - 処置タイミングを3グループに分散（Staggered adoption）
#     G=4: 早期処置グループ（25ユニット）
#     G=6: 中期処置グループ（25ユニット）
#     G=8: 後期処置グループ（25ユニット）
#     G=0: 未処置グループ  （25ユニット）
#   - 真のATT = 2.0（処置後は期間ごとに線形増加する効果を設定）
# ============================================================

set.seed(42)

n_units <- 100
n_periods <- 10

# ユニットIDと処置グループの割り当て
units <- data.frame(
  unit_id = 1:n_units,
  group = rep(c(4, 6, 8, 0), each = n_units / 4)  # 0 = never-treated
)

# ユニット固定効果（ユニットごとの水準差）
units$unit_fe <- rnorm(n_units, mean = 0, sd = 2)

# 時間固定効果（共通トレンド）
time_fe <- data.frame(
  period = 1:n_periods,
  time_fe = seq(0, 2, length.out = n_periods)
)

# パネルデータ展開
panel <- merge(
  units[rep(seq_len(n_units), each = n_periods), ],
  time_fe[rep(seq_len(n_periods), times = n_units), ],
  by = NULL
)
panel$period <- rep(1:n_periods, times = n_units)
panel <- panel[order(panel$unit_id, panel$period), ]
rownames(panel) <- NULL

# 処置ダミー：group > 0 かつ period >= group のとき処置済み
panel$treated <- as.integer(panel$group > 0 & panel$period >= panel$group)

# 処置後の相対期間（イベント時間）
panel$event_time <- ifelse(
  panel$group > 0,
  panel$period - panel$group,
  NA
)

# 真の処置効果：処置後に期間が進むほど効果増大（dynamic effect）
# event_time = 0 で +1.0、以降 +0.5/期 ずつ増加
true_effect <- function(et) {
  ifelse(is.na(et) | et < 0, 0, 1.0 + 0.5 * et)
}

panel$treatment_effect <- true_effect(panel$event_time)

# アウトカム変数（unit FE + time FE + 処置効果 + 誤差）
panel$y <- panel$unit_fe + panel$time_fe +
  panel$treatment_effect + rnorm(nrow(panel), 0, 1)

# 分析に不要な列を整理して保存
panel_clean <- panel[, c("unit_id", "period", "group", "treated",
                         "event_time", "y")]

saveRDS(panel_clean, "staggered_did_data.rds")
write.csv(panel_clean, "staggered_did_data.csv", row.names = FALSE)

cat("=== データ生成完了 ===\n")
cat(sprintf("観測数: %d (%d units × %d periods)\n",
            nrow(panel_clean), n_units, n_periods))
cat("\n処置グループ別サンプルサイズ:\n")
print(table(unique(panel_clean[, c("unit_id", "group")])$group))
cat("\nアウトカム変数の要約統計:\n")
print(summary(panel_clean$y))
