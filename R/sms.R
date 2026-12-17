# 아침 알림: 내용 구성, 텔레그램 봇 발송, 같은 날 중복 발송 방지, 로그.
# 문자(SMS) 대신 텔레그램을 쓰는 이유: 국내 문자 서비스(솔라피 등)는 2026-12-14 이후 발급 키의 해외 IP 발송을 막고
# 발송 서버의 고정 IP 등록을 요구한다. GitHub Actions에는 고정 국내 IP가 없다. 텔레그램 Bot API는 IP 제한이 없다.
# 토큰과 chat id는 코드·설정 파일에 적지 않고 환경변수(GitHub Secrets)에서만 읽는다.
#   TELEGRAM_BOT_TOKEN, TELEGRAM_CHAT_ID
# 둘 중 하나라도 없으면 보내지 않고 문구만 logs/outbox/에 저장한다(교수님 재현 환경 포함).
# 로그는 공개 저장소에 커밋되므로 chat id는 뒤 4자리만, 토큰은 오류 문구에서도 지운다.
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
  # Gemini 분석이 있으면 한 줄 결론과 핵심 변수를 먼저 보여 준다(근거 번호는 알림에서 뺀다).
  headline <- ai$deep$briefing$headline
  strip_refs <- function(x) trimws(gsub("\\s*\\[[A-Z]{1,2}[0-9]+\\]", "", x))
  if (is.character(headline) && length(headline) == 1L && nzchar(headline)) {
    vars <- vapply(head(ai$deep$briefing$variables, 3), function(v) strip_refs(v$variable), "")
    issues <- c(paste0("AI: ", strip_refs(headline)), if (length(vars)) paste0("핵심 변수: ", paste(vars, collapse = " · ")), head(issues, 1))
  }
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
notify_env <- function() {
  v <- Sys.getenv(c("TELEGRAM_BOT_TOKEN", "TELEGRAM_CHAT_ID"))
  # Secrets에 붙여 넣을 때 섞이기 쉬운 공백·줄바꿈·따옴표·"bot" 접두어를 걷어낸다.
  v <- gsub("^[\"' ]+|[\"' ]+$", "", trimws(v))
  v[1] <- sub("^bot", "", v[1])
  if (any(!nzchar(v))) return(NULL)
  list(token = v[[1]], chat = v[[2]])
}
mask_id <- function(x) paste0("***", substring(x, nchar(x) - 3))
telegram_send <- function(text, env) {
  resp <- httr2::request(paste0("https://api.telegram.org/bot", env$token, "/sendMessage")) |>
    httr2::req_body_json(list(chat_id = env$chat, text = enc2utf8(text)), auto_unbox = TRUE) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_error(is_error = function(r) FALSE) |>
    httr2::req_perform()
  out <- tryCatch(httr2::resp_body_json(resp), error = function(e) list())
  if (!isTRUE(out$ok)) {
    code <- httr2::resp_status(resp)
    hint <- if (code == 401) " → TELEGRAM_BOT_TOKEN이 틀렸거나 폐기된 토큰입니다. BotFather의 최신 토큰을 Secrets에 다시 넣으세요."
            else if (code %in% c(400, 403)) " → TELEGRAM_CHAT_ID가 틀렸거나 봇에게 먼저 메시지를 보내지 않았습니다."
            else ""
    stop("텔레그램 발송 실패 (HTTP ", code, "): ", out$description %||% "", hint, call. = FALSE)
  }
  paste0("message_id ", out$result$message_id)
}
# PC 실행(BRIEF_LOCAL=1): 공개 링크가 없으므로 리포트 HTML 파일을 텔레그램 문서로 함께 보낸다.
telegram_document <- function(path, env, caption = "") {
  resp <- httr2::request(paste0("https://api.telegram.org/bot", env$token, "/sendDocument")) |>
    httr2::req_body_multipart(chat_id = env$chat, caption = enc2utf8(caption), document = curl::form_file(path, type = "text/html")) |>
    httr2::req_timeout(60) |> httr2::req_retry(max_tries = 3) |>
    httr2::req_error(is_error = function(r) FALSE) |> httr2::req_perform()
  out <- tryCatch(httr2::resp_body_json(resp), error = function(e) list())
  if (!isTRUE(out$ok)) stop("리포트 파일 발송 실패 (HTTP ", httr2::resp_status(resp), "): ", out$description %||% "", call. = FALSE)
  paste0("document ", out$result$message_id)
}
`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
# 결과: "sent"(텔레그램 발송), "saved"(키 없음 → 문구만 저장), "duplicate", "failed". logs/last_sms_status.txt에도 남긴다.
deliver_message <- function(text, code, day = day_of(Sys.time()), force = FALSE, test = FALSE, attachment = NULL) {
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
  env <- notify_env()
  if (is.null(env)) return(done("saved", paste("발송 설정 없음 → 문구만 저장", basename(path))))
  if (!force && !test && already_sent(code, day)) return(done("duplicate", "오늘 이미 발송함(중복 방지)"))
  r <- tryCatch({
    m <- telegram_send(text, env)
    if (length(attachment) && file.exists(attachment)) m <- paste(m, "+", telegram_document(attachment, env, "StockBrief 리포트 (파일을 열면 브라우저로 보입니다)"))
    m
  }, error = function(e) e)
  if (inherits(r, "error")) return(done("failed", gsub(env$token, "<token>", conditionMessage(r), fixed = TRUE)))
  done("sent", paste(if (test) "시험 발송" else "발송", "→ 텔레그램 chat", mask_id(env$chat), r))
}
