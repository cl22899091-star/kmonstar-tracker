# K-MONSTAR 銷量監測（GitHub Actions 版，多活動 + 分成員）
# 由 workflow 每 5 分鐘觸發；CSV 和 dashboard 會被 commit 回倉庫。
#
# 分成員原理：每個成員是一個 variant，店家庫存從 0 開始超賣接單，
# 所以「已售 = -inventory_quantity」。程式會自動驗證：
# 各成員已售加總若等於 total_sold，代表推算正確。

library(httr2)

# ====== 設定（加活動就在這裡多加一組）======
products <- list(
  list(
    id = "fansign", title = "OURBIRTHDAY 台北簽名會", mode = "total",
    url = "https://www.kmonstar.com.tw/products/270102-ourbirthday-1st-single-album-our-birthday-%E5%B0%88%E8%BC%AF%E7%99%BC%E8%A1%8C%E7%B4%80%E5%BF%B5%E7%B0%BD%E5%90%8D%E6%9C%83-in-taipei.json",
    deadline = as.POSIXct("2026-12-21 23:59:00", tz = "Asia/Taipei")
  ),
  list(
    id = "polaroid", title = "OURBIRTHDAY 1:1 拍立得合照", mode = "member",
    url = "https://www.kmonstar.com.tw/products/270102-ourbirthday-1st-single-album-our-birthday-11-%E6%8B%8D%E7%AB%8B%E5%BE%97%E5%90%88%E7%85%A7%E6%B4%BB%E5%8B%95-in-taipei.json",
    deadline = as.POSIXct("2026-12-21 23:59:00", tz = "Asia/Taipei")
  ),
  list(
    id = "polaroid71", title = "OURBIRTHDAY 7:1 拍立得合照", mode = "total",
    url = "https://www.kmonstar.com.tw/products/270102-ourbirthday-1st-single-album-our-birthday-71-%E6%8B%8D%E7%AB%8B%E5%BE%97%E5%90%88%E7%85%A7%E6%B4%BB%E5%8B%95-in-taipei.json",
    deadline = as.POSIXct("2026-12-21 23:59:00", tz = "Asia/Taipei")
  ),
  list(
    id = "nmixx_fansign", title = "NMIXX 面對面簽名會", mode = "total",
    url = "https://www.kmonstar.com.tw/products/%E6%87%89%E5%8B%9F-270117-nmixx-6th-ep-strange-muse-%E5%B0%88%E8%BC%AF%E7%99%BC%E8%A1%8C%E7%B4%80%E5%BF%B5%E7%B0%BD%E5%90%8D%E6%9C%83-in-taipei.json",
    deadline = as.POSIXct("2026-12-26 23:59:00", tz = "Asia/Taipei")
  ),
  list(
    id = "nmixx_sign11", title = "NMIXX 1:1 面對面簽名會", mode = "member",
    url = "https://www.kmonstar.com.tw/products/%E6%87%89%E5%8B%9F-270117-nmixx-6th-ep-strange-muse-11-%E5%B0%88%E8%BC%AF%E7%99%BC%E8%A1%8C%E7%B4%80%E5%BF%B5%E7%B0%BD%E5%90%8D%E6%9C%83-in-taipei.json",
    deadline = as.POSIXct("2026-12-26 23:59:00", tz = "Asia/Taipei")
  ),
  list(
    id = "nmixx_polaroid", title = "NMIXX 1:1 拍立得合照", mode = "member",
    url = "https://www.kmonstar.com.tw/products/%E6%87%89%E5%8B%9F-270117-nmixx-6th-ep-strange-muse-11-%E6%8B%8D%E7%AB%8B%E5%BE%97%E5%90%88%E7%85%A7%E6%B4%BB%E5%8B%95-in-taipei.json",
    deadline = as.POSIXct("2026-12-26 23:59:00", tz = "Asia/Taipei")
  ),
  list(
    id = "obd2_fansign", title = "OURBIRTHDAY 二輪台北簽名會", mode = "total",
    url = "https://www.kmonstar.com.tw/products/270103-ourbirthday-1st-single-album-our-birthday-%E5%B0%88%E8%BC%AF%E7%99%BC%E8%A1%8C%E7%B4%80%E5%BF%B5%E7%B0%BD%E5%90%8D%E6%9C%83-in-taipei.json",
    deadline = as.POSIXct("2026-12-28 23:59:00", tz = "Asia/Taipei")
  ),
  list(
    id = "obd2_polaroid", title = "OURBIRTHDAY 二輪 1:1 拍立得合照", mode = "member",
    url = "https://www.kmonstar.com.tw/products/270103-ourbirthday-1st-single-album-our-birthday-11-%E6%8B%8D%E7%AB%8B%E5%BE%97%E5%90%88%E7%85%A7%E6%B4%BB%E5%8B%95-in-taipei.json",
    deadline = as.POSIXct("2026-12-28 23:59:00", tz = "Asia/Taipei")
  ),
  list(
    id = "obd2_deco", title = "OURBIRTHDAY 二輪 1:1 咕卡活動", mode = "member",
    url = "https://www.kmonstar.com.tw/products/270103-ourbirthday-1st-single-album-our-birthday-11-%E5%92%95%E5%8D%A1%E6%B4%BB%E5%8B%95-in-taipei.json",
    deadline = as.POSIXct("2026-12-28 23:59:00", tz = "Asia/Taipei")
  )
)
# mode = "total"  只看總量（variant 是同意勾選框那種）
# mode = "member" 分成員（option1 是成員名那種）
# ============================================

now_tpe <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "Asia/Taipei")

fetch_product <- function(p) {
  d <- request(p$url) |>
    req_user_agent("Mozilla/5.0") |>
    req_timeout(20) |>
    req_perform() |>
    resp_body_json()
  if (!is.null(d$product)) d <- d$product
  if (p$mode == "member") {
    rows <- do.call(rbind, lapply(d$variants, function(v) data.frame(
      member = trimws(v$option1),
      sold = as.integer(-v$inventory_quantity),
      stringsAsFactors = FALSE)))
    # 驗證：成員加總 vs total_sold
    if (sum(rows$sold) != as.integer(d$total_sold)) {
      cat("警告：", p$title, "成員加總", sum(rows$sold),
          "≠ total_sold", d$total_sold, "，庫存起點可能不是 0\n")
    }
    rows
  } else {
    data.frame(member = "總量", sold = as.integer(d$total_sold),
               stringsAsFactors = FALSE)
  }
}

sections <- c()
for (p in products) {
  log_file <- paste0("log_", p$id, ".csv")
  log <- if (file.exists(log_file)) read.csv(log_file, stringsAsFactors = FALSE) else NULL

  if (Sys.time() <= p$deadline) {
    cur <- tryCatch(fetch_product(p), error = function(e) {
      cat(now_tpe(), p$title, "抓取失敗：", conditionMessage(e), "\n"); NULL
    })
    if (!is.null(cur)) {
      for (i in seq_len(nrow(cur))) {
        prev <- if (!is.null(log)) tail(log$sold[log$member == cur$member[i]], 1) else numeric(0)
        if (length(prev) == 0 || cur$sold[i] != prev) {
          row <- data.frame(time = now_tpe(), member = cur$member[i],
                            sold = cur$sold[i],
                            change = if (length(prev) == 0) NA else cur$sold[i] - prev)
          write.table(row, log_file, sep = ",", row.names = FALSE, quote = FALSE,
                      append = file.exists(log_file), col.names = !file.exists(log_file),
                      fileEncoding = "UTF-8")
          log <- rbind(log, row)
          cat(now_tpe(), p$title, cur$member[i], "已售", cur$sold[i], "\n")
        }
      }
    }
  } else {
    cat(now_tpe(), p$title, "已過截止，不再抓取\n")
  }

  if (!is.null(log) && nrow(log) > 0) {
    log$dt <- as.POSIXct(log$time, tz = "Asia/Taipei")
    now <- Sys.time()
    # 某成員在「幾分鐘前」的已售（取該時間點之前最後一筆；沒有就用最早一筆）
    sold_ago <- function(member, mins) {
      rows <- log[log$member == member, ]
      past <- rows[rows$dt <= now - mins * 60, ]
      if (nrow(past) > 0) tail(past$sold, 1) else rows$sold[1]
    }
    latest <- do.call(rbind, lapply(split(log, log$member), tail, 1))
    latest <- latest[order(-latest$sold), ]
    latest$d5 <- latest$sold - sapply(latest$member, sold_ago, mins = 5)
    latest$d60 <- latest$sold - sapply(latest$member, sold_ago, mins = 60)
    fmt_delta <- function(x) ifelse(x > 0, paste0("+", x), as.character(x))
    member_rows <- paste0("<tr><td>", latest$member, "</td><td>", latest$sold,
                          "</td><td>", fmt_delta(latest$d5),
                          "</td><td>", fmt_delta(latest$d60),
                          "</td><td>", latest$time, "</td></tr>", collapse = "\n")
    sections <- c(sections, sprintf(
      '<div class="card"><h1>%s</h1><div class="sub">總已售（近5分鐘 %s／近1小時 %s）</div>
       <div class="big">%d</div>
       <table><tr><th>成員</th><th>已售</th><th>近5分鐘</th><th>近1小時</th><th>最後變化</th></tr>%s</table></div>',
      p$title, fmt_delta(sum(latest$d5)), fmt_delta(sum(latest$d60)),
      sum(latest$sold), member_rows))
  }
}

dir.create("docs", showWarnings = FALSE)
html <- sprintf('<!DOCTYPE html>
<html lang="zh-Hant"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<meta http-equiv="refresh" content="60">
<title>K-MONSTAR 銷量監測</title>
<style>
body{font-family:-apple-system,"PingFang TC","Microsoft JhengHei",sans-serif;
     margin:0;padding:20px;background:#fff7fa;color:#333}
.card{background:#fff;border-radius:16px;padding:24px;margin-bottom:20px;
      box-shadow:0 2px 12px rgba(0,0,0,.06)}
h1{font-size:20px;margin:0 0 8px}
.big{font-size:48px;font-weight:800;color:#e75480;line-height:1.1}
.sub{color:#888;font-size:14px}
table{width:100%%;border-collapse:collapse;margin-top:12px;font-size:15px}
th,td{padding:8px;border-bottom:1px solid #f3e3ea;text-align:left}
</style></head><body>%s
<div class="sub">頁面每分鐘自動刷新；數據每 5 分鐘抓一次</div>
</body></html>', paste(sections, collapse = "\n"))
writeLines(html, "docs/index.html", useBytes = TRUE)
cat("dashboard 已更新\n")
