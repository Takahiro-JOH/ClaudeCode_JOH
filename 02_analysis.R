# ============================================================
# 02_analysis.R
# Staggered DiD 分析
#
# 推定手法:
#   1. Callaway & Sant'Anna (2021) — `did` パッケージ
#      グループ×期間別のATT(g,t)を推定し、集計
#   2. Sun & Abraham (2021) — `fixest` パッケージ
#      interaction-weighted estimator による動的効果推定
#   （比較用）naiveな2way FE推定も掲載
# ============================================================

library(did)       # Callaway & Sant'Anna (2021)
library(fixest)    # Sun & Abraham (2021)
library(dplyr)

panel <- readRDS("staggered_did_data.rds")

cat("=== 1. Callaway & Sant'Anna (2021) ===\n")

cs_result <- att_gt(
  yname    = "y",
  tname    = "period",
  idname   = "unit_id",
  gname    = "group",       # 0 = never-treated
  data     = panel,
  control_group = "nevertreated",
  est_method = "reg"
)

# 動的効果（イベントスタディ）への集計
cs_dynamic <- aggte(cs_result, type = "dynamic", na.rm = TRUE)
summary(cs_dynamic)

# 全体ATTへの集計
cs_simple <- aggte(cs_result, type = "simple", na.rm = TRUE)
cat(sprintf("\n全体ATT: %.4f (SE: %.4f)\n",
            cs_simple$overall.att, cs_simple$overall.se))

saveRDS(cs_dynamic, "cs_dynamic_result.rds")
saveRDS(cs_result,  "cs_att_gt_result.rds")


cat("\n=== 2. Sun & Abraham (2021) via fixest ===\n")

# never-treated を cohort = 0 → fixest では Inf で表現
panel_sa <- panel %>%
  mutate(cohort = if_else(group == 0, Inf, as.numeric(group)))

sa_result <- feols(
  y ~ sunab(cohort, period) | unit_id + period,
  data    = panel_sa,
  cluster = ~unit_id
)

summary(sa_result)
iplot(sa_result, main = "Sun & Abraham: Event Study (console check)")

saveRDS(sa_result, "sa_result.rds")


cat("\n=== 3. 参考: naive 2way FE ===\n")

twfe <- feols(
  y ~ treated | unit_id + period,
  data    = panel,
  cluster = ~unit_id
)
summary(twfe)
cat("（注）処置タイミングが不均質な場合、2way FEは負のウェイトが生じバイアスあり\n")
