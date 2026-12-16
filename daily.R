# 매일 아침 실행용 (GitHub Actions 예약 또는 직접 실행)
#   Rscript daily.R        : 설정 종목을 온라인 수집해 docs/에 휴대폰용 리포트를 만들고 아침 알림 문구를 저장
# 결과: docs/index.html(최신), docs/reports/<날짜>_<코드>.html, docs/sms.txt, logs/outbox/, logs/run_log.csv
source("R/load.R", encoding = "UTF-8")
cfg <- read_config()
today <- day_of(Sys.time())
report_base <- function() {
  if (nzchar(cfg$report_url)) return(sub("/?$", "/", cfg$report_url))
  repo <- Sys.getenv("GITHUB_REPOSITORY")
  if (nzchar(repo)) {
    parts <- strsplit(repo, "/")[[1]]
    return(paste0("https://", tolower(parts[1]), ".github.io/", parts[2], "/"))
  }
  "docs/"
}
if (cfg$weekdays_only && format(today, "%u") %in% c("6", "7") && Sys.getenv("BRIEF_FORCE") != "1") {
  log_event("daily", "skip", paste(today, "주말 · weekdays_only=yes"))
  quit(save = "no", status = 0)
}
r <- tryCatch(run_brief(cfg$stock, Sys.getenv("BRIEF_MODE", "live"), out_dir = "output"), error = function(e) e)
if (inherits(r, "error")) {
  log_event("build", "fail", conditionMessage(r))
  quit(save = "no", status = 1)
}
dir.create("docs/reports", recursive = TRUE, showWarnings = FALSE)
name <- paste0(today, "_", cfg$stock, ".html")
file.copy(r$path, file.path("docs/reports", name), overwrite = TRUE)
file.copy(r$path, "docs/index.html", overwrite = TRUE)
url <- paste0(report_base(), "reports/", name)
text <- compose_sms(r$stock, r$ai, url, today)
writeLines(enc2utf8(text), "docs/sms.txt", useBytes = TRUE)
write_json_file(list(date = as.character(today), code = cfg$stock, url = url, price_date = r$stock$latest$date,
                     mode = r$stock$mode, message = text), "docs/latest.json")
log_event("build", "ok", paste(cfg$stock, "시세", r$stock$latest$date, "·", r$stock$mode, "·", url))
deliver_message(text, cfg$stock, today, force = Sys.getenv("BRIEF_FORCE") == "1")
cat("\n----- 아침 알림 문구 -----\n", text, "\n", sep = "")
