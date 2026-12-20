# K-MONSTAR 銷量監測（GitHub Actions 版：跑一次抓一次就結束）
# 由 workflow 每 5 分鐘觸發；CSV 和 dashboard.html 會被 commit 回倉庫。

library(httr2)

# ====== 設定（換活動只改這裡）======
url      <- "https://www.kmonstar.com.tw/products/270102-ourbirthday-1st-single-album-our-birthday-%E5%B0%88%E8%BC%AF%E7%99%BC%E8%A1%8C%E7%B4%80%E5%BF%B5%E7%B0%BD%E5%90%8D%E6%9C%83-in-taipei.json"
title    <- "OURBIRTHDAY 台北簽名會"
deadline <- as.POSIXct("2026-12-21 23:59:00", tz = "Asia/Taipei")
log_file <- "kmonstar_log.csv"
# =====================================

# GitHub 伺服器是 UTC，顯示時間統一轉台北
now_tpe <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "Asia/Taipei")

if (Sys.time() > deadline) {
  cat(now_tpe(), "已過應募截止，不再抓取。\n")
  quit(save = "no", status = 0)
}

d <- request(url) |>
  req_user_agent("Mozilla/5.0") |>
  req_timeout(20) |>
  req_perform() |>
  resp_body_json()
if (!is.null(d$product)) d <- d$product

total_sold <- as.integer(d$total_sold)
inventory  <- sum(sapply(d$variants, function(v) v$inventory_quantity))

log <- if (file.exists(log_file)) read.csv(log_file, stringsAsFactors = FALSE) else NULL
last_sold <- if (!is.null(log) && nrow(log) > 0) tail(log$total_sold, 1) else NULL

if (is.null(last_sold) || total_sold != last_sold) {
  row <- data.frame(
    time = now_tpe(), total_sold = total_sold, inventory = inventory,
    change = if (is.null(last_sold)) NA else total_sold - last_sold
  )
  write.table(row, log_file, sep = ",", row.names = FALSE, quote = FALSE,
              append = file.exists(log_file), col.names = !file.exists(log_file))
  log <- rbind(log, row)
  cat(now_tpe(), "已售", total_sold, "\n")
} else {
  cat(now_tpe(), "無變化，已售", total_sold, "\n")
}

# 產生手機看的 dashboard.html（放 docs/ 給 GitHub Pages 用）
dir.create("docs", showWarnings = FALSE)
latest <- tail(log, 1)
rows <- paste0(
  "<tr><td>", rev(log$time), "</td><td>", rev(log$total_sold),
  "</td><td>", ifelse(is.na(rev(log$change)), "-", sprintf("%+d", rev(log$change))),
  "</td></tr>", collapse = "\n")
html <- sprintf('<!DOCTYPE html>
<html lang="zh-Hant"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<meta http-equiv="refresh" content="60">
<title>%s 銷量監測</title>
<style>
body{font-family:-apple-system,"PingFang TC","Microsoft JhengHei",sans-serif;
     margin:0;padding:24px;background:#fff7fa;color:#333}
.card{background:#fff;border-radius:16px;padding:24px;box-shadow:0 2px 12px rgba(0,0,0,.06)}
h1{font-size:20px;margin:0 0 8px}
.big{font-size:56px;font-weight:800;color:#e75480;line-height:1.1}
.sub{color:#888;font-size:14px}
table{width:100%%;border-collapse:collapse;margin-top:16px;font-size:15px}
th,td{padding:8px;border-bottom:1px solid #f3e3ea;text-align:left}
</style></head><body>
<div class="card">
<h1>%s</h1>
<div class="sub">目前已售（本）</div>
<div class="big">%d</div>
<div class="sub">最後更新：%s 台北時間（每分鐘自動刷新）</div>
<table><tr><th>時間</th><th>已售</th><th>變化</th></tr>
%s
</table>
</div></body></html>',
  title, title, latest$total_sold, latest$time, rows)
writeLines(html, "docs/index.html", useBytes = TRUE)
cat("dashboard 已更新\n")
