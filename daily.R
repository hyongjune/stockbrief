# 매일 아침 실행용 (GitHub Actions 예약 또는 직접 실행)
#   Rscript daily.R        : 설정 종목을 온라인 수집해 docs/에 휴대폰용 리포트를 만들고 아침 알림 문구를 저장
#   BRIEF_WAIT=1     : 예약 실행. 준비가 send_time보다 빨리 끝나면 그 시각까지 기다렸다 보낸다(최대 60분)
#   BRIEF_TEST_SMS=1 : 시험 발송. 문구 앞에 [시험 발송]을 붙이고 중복 방지와 무관하게 1회 보낸다
# 결과: docs/index.html(최신), docs/reports/<날짜>_<코드>.html, docs/sms.txt, logs/outbox/, logs/run_log.csv, logs/sms_log.csv
source("R/load.R", encoding = "UTF-8")
cfg <- read_config()
today <- day_of(Sys.time())
local_run <- Sys.getenv("BRIEF_LOCAL") == "1"   # 내 PC 예약 실행: 리포트 파일을 텔레그램으로 직접 보냄
report_base <- function() {
  if (local_run) return("")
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
url <- if (local_run) "첨부한 HTML 파일" else paste0(report_base(), "reports/", name)
text <- compose_sms(r$stock, r$ai, url, today)
writeLines(enc2utf8(text), "docs/sms.txt", useBytes = TRUE)
write_json_file(list(date = as.character(today), code = cfg$stock, url = url, price_date = r$stock$latest$date,
                     mode = r$stock$mode, message = text), "docs/latest.json")
log_event("build", "ok", paste(cfg$stock, "시세", r$stock$latest$date, "·", r$stock$mode, "·", url))
test_sms <- Sys.getenv("BRIEF_TEST_SMS") == "1"
if (Sys.getenv("BRIEF_WAIT") == "1" && !test_sms) {
  target <- as.POSIXct(paste(today, cfg$send_time), format = "%Y-%m-%d %H:%M", tz = "Asia/Seoul")
  gap <- as.numeric(difftime(target, Sys.time(), units = "secs"))
  if (gap > 0 && gap <= 3600) {
    log_event("message", "wait", paste0(cfg$send_time, " KST까지 ", round(gap / 60), "분 대기"))
    Sys.sleep(gap)
  }
}
deliver_message(text, cfg$stock, today, test = test_sms, attachment = if (local_run) file.path("docs/reports", name))
cat("\n----- 아침 알림 문구 -----\n", text, "\n", sep = "")
