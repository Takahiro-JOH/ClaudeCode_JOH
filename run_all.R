# ============================================================
# run_all.R
# 全スクリプトを順番に実行するエントリーポイント
#
# 必要パッケージ:
#   install.packages(c("did", "fixest", "broom", "dplyr", "ggplot2"))
# ============================================================

# 作業ディレクトリをこのファイルの場所に設定
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
# RStudio外から実行する場合は以下を使用:
# setwd("/path/to/ClaudeCode_JOH")

source("01_create_data.R")
source("02_analysis.R")
source("03_event_study_plot.R")
