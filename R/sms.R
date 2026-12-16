# 아침 알림 문구: 내용 구성, 같은 날 중복 생성 방지, 로그.
# 문자 발송 서비스 연동은 사용자 결정으로 제외했다. 문구는 docs/sms.txt와 logs/outbox/에 남고,
# 리포트 페이지 상단 링크와 함께 휴대폰에서 확인한다. 이후 문자·메신저 서비스를 붙일 때 deliver_message만 바꾸면 된다.
sms_log_path <- "logs/sms_log.csv"
log_event <- function(stage, status, detail = "", path = "logs/run_log.csv") {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  row <- data.frame(time = timestamp(Sys.time()), stage = stage, status = status,
                    detail = substr(gsub("[\r\n]+", " ", detail), 1, 300))
  write.table(row, path, sep = ",", row.names = FALSE, col.names = !file.exists(path), append = file.exists(path), fileEncoding = "UTF-8")
  message("[", stage, "] ", status, if (nzchar(detail)) paste0(" · ", detail))
}
short_pct <- function(x, unit = "%") ifelse(is.finite(x), paste0(ifelse(x > 0, "+", ""), formatC(x, format = "f", digits = 1), unit), "-")
# 핵심 이슈 1~2줄: 반복 보도가 가장 많은 기사 제목과 증권사 목표주가
sms_issues <- function(stock, ai) {
  out <- character()
  press <- stock$research$press$items
  if (length(press)) {
    t <- press[[1]]$title
    out <- c(out, paste0(substr(t, 1, 34), if (nchar(t) > 34) "…" else ""))
  }
  an <- Filter(function(x) !is.null(x$target_price) && !is.na(x$target_price), stock$research$analyst$items)
  if (length(an)) out <- c(out, paste0("증권사 목표가 ", paste(vapply(head(an, 2), function(x) paste(sub("증권$|투자증권$", "", x$source), x$target_price), ""), collapse = ", ")))
  else if (length(press) > 1) {
    t <- press[[2]]$title
    out <- c(out, paste0(substr(t, 1, 34), if (nchar(t) > 34) "…" else ""))
  }
  head(out, 2)
}
compose_sms <- function(stock, ai, url, today = day_of(Sys.time())) {
  q <- stock$latest
  last_day <- as.Date(q$date)
  # 오늘 기준 직전 평일. 이보다 오래된 시세면 새 시세가 없는 날(휴장·수집 실패)로 보고 마지막 거래일을 밝힌다.
  prev <- today - 1
  while (format(prev, "%u") %in% c("6", "7")) prev <- prev - 1
  stale <- last_day < prev || identical(stock$mode, "snapshot")
  date_label <- if (stale) paste0("마지막 거래일 ", format(last_day, "%m/%d")) else paste0(format(last_day, "%m/%d"), " 종가 기준")
  issues <- sms_issues(stock, ai)
  lines <- c(paste0("[StockBrief] ", stock$name, " ", date_label),
             paste0(formatC(q$close, format = "f", digits = 0, big.mark = ","), "원 (", short_pct(q$daily), ") · 20일 ", short_pct(q$momentum),
                    " · 코스피比 ", short_pct(q$relative, "%p"), if (!is.null(q$market_date)) paste0("(", format(as.Date(q$market_date), "%m/%d"), ")") else ""),
             if (length(issues)) paste0("- ", issues),
             paste0("전체: ", url))
  paste(lines, collapse = "\n")
}
already_sent <- function(code, day, path = sms_log_path) {
  if (!file.exists(path)) return(FALSE)
  log <- read.csv(path, colClasses = "character", fileEncoding = "UTF-8")
  any(log$code == code & log$date == as.character(day) & log$status == "sent")
}
record_sms <- function(code, day, status, detail, path = sms_log_path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  row <- data.frame(date = as.character(day), time = timestamp(Sys.time()), code = code, status = status, detail = substr(detail, 1, 200))
  write.table(row, path, sep = ",", row.names = FALSE, col.names = !file.exists(path), append = file.exists(path), fileEncoding = "UTF-8")
}
deliver_message <- function(text, code, day = day_of(Sys.time()), force = FALSE) {
  if (!force && already_sent(code, day)) {
    log_event("message", "skip", paste(day, code, "오늘 문구 이미 생성됨(중복 방지)"))
    return(invisible("duplicate"))
  }
  dir.create("logs/outbox", recursive = TRUE, showWarnings = FALSE)
  path <- file.path("logs/outbox", paste0(day, "_", code, ".txt"))
  writeLines(enc2utf8(text), path, useBytes = TRUE)
  record_sms(code, day, "sent", paste("outbox", basename(path)))
  log_event("message", "ok", paste("알림 문구 저장", path))
  invisible(path)
}
