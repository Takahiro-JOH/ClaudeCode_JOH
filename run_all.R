# ============================================================
# run_all.R
# 全スクリプトを順番に実行するエントリーポイント
#
# 必要パッケージ:
#   install.packages(c("did", "fixest", "broom", "dplyr", "ggplot2"))
# ============================================================

# 作業ディレクトリをこのファイルの場所に自動設定
tryCatch(
  setwd(dirname(rstudioapi::getActiveDocumentContext()$path)),
  error = function(e) {
    # rstudioapi が使えない場合は現在の作業ディレクトリをそのまま使用
    message("作業ディレクトリ: ", getwd())
  }
)

source("01_create_data.R")
source("02_analysis.R")
source("03_event_study_plot.R")
