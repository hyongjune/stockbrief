# 아침 알림 문구: 내용 구성, 솔라피(SOLAPI) 문자 발송, 같은 날 중복 발송 방지, 로그.
# 키와 전화번호는 코드·설정 파일에 적지 않고 환경변수(GitHub Secrets)에서만 읽는다.
#   SOLAPI_API_KEY, SOLAPI_API_SECRET, SMS_FROM(솔라피에 등록한 발신번호), SMS_TO(받을 번호)
# 넷 중 하나라도 없으면 발송하지 않고 문구만 logs/outbox/에 저장한다(교수님 재현 환경 포함).
# 로그는 공개 저장소에 커밋되므로 번호는 뒤 4자리만 남긴다.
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
sms_env <- function() {
  v <- Sys.getenv(c("SOLAPI_API_KEY", "SOLAPI_API_SECRET", "SMS_FROM", "SMS_TO"))
  v[3:4] <- gsub("[^0-9]", "", v[3:4])
  if (any(!nzchar(v))) return(NULL)
  list(key = v[[1]], secret = v[[2]], from = v[[3]], to = v[[4]])
}
mask_phone <- function(x) paste0("***", substring(x, nchar(x) - 3))
# 솔라피 인증 헤더: HMAC-SHA256(date + salt, API Secret), date는 UTC ISO 8601 (서버 시각 ±15분 이내)
solapi_auth <- function(key, secret, now = Sys.time()) {
  date <- format(now, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  salt <- paste(as.character(openssl::rand_bytes(16)), collapse = "")
  sig <- as.character(openssl::sha256(paste0(date, salt), key = secret))
  paste0("HMAC-SHA256 apiKey=", key, ", date=", date, ", salt=", salt, ", signature=", sig)
}
solapi_send <- function(text, env) {
  body <- list(messages = list(list(to = env$to, from = env$from, text = enc2utf8(text))))
  resp <- httr2::request("https://api.solapi.com/messages/v4/send-many/detail") |>
    httr2::req_headers(Authorization = solapi_auth(env$key, env$secret)) |>
    httr2::req_body_json(body, auto_unbox = TRUE) |>
    httr2::req_timeout(30) |>
    httr2::req_error(is_error = function(r) FALSE) |>
    httr2::req_perform()
  out <- tryCatch(httr2::resp_body_json(resp), error = function(e) list())
  failed <- out$failedMessageList
  if (httr2::resp_status(resp) >= 300 || length(failed)) {
    why <- if (length(failed)) paste(failed[[1]]$statusCode, failed[[1]]$statusMessage) else paste(out$errorCode, out$errorMessage)
    stop("솔라피 발송 실패 (HTTP ", httr2::resp_status(resp), "): ", why, call. = FALSE)
  }
  paste0("groupId ", out$groupInfo$groupId %||% out$groupInfo$`_id` %||% "")
}
`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
# 결과: "sent"(문자 발송), "saved"(키 없음 → 문구만 저장), "duplicate", "failed". logs/last_sms_status.txt에도 남긴다.
deliver_message <- function(text, code, day = day_of(Sys.time()), force = FALSE, test = FALSE) {
  status_file <- "logs/last_sms_status.txt"
  dir.create("logs/outbox", recursive = TRUE, showWarnings = FALSE)
  done <- function(st, detail) {
    record_sms(code, day, st, detail)
    log_event("message", st, detail)
    writeLines(paste(st, day, code, detail), status_file, useBytes = TRUE)
    invisible(st)
  }
  if (test) text <- paste0("[시험 발송] ", text)
  path <- file.path("logs/outbox", paste0(day, "_", code, if (test) "_test", ".txt"))
  writeLines(enc2utf8(text), path, useBytes = TRUE)
  env <- sms_env()
  if (is.null(env)) return(done("saved", paste("발송 설정 없음 → 문구만 저장", basename(path))))
  if (!force && !test && already_sent(code, day)) return(done("duplicate", "오늘 이미 발송함(중복 방지)"))
  r <- tryCatch(solapi_send(text, env), error = function(e) e)
  if (inherits(r, "error")) return(done("failed", conditionMessage(r)))
  done("sent", paste(if (test) "시험 발송" else "발송", "→", mask_phone(env$to), r))
}
