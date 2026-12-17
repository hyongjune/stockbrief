# 자동 검증: 프로젝트 폴더에서 source("checks/verify.R", encoding = "UTF-8") 또는 Rscript checks/verify.R
# 인터넷·API 키 없이 저장 자료만으로 확인한다.
source("R/load.R", encoding = "UTF-8")
Sys.setenv(BRIEF_NO_AI = "1")  # 검증은 저장 자료만 쓰고 Gemini를 부르지 않는다.
ok <- function(cond, msg) { if (!isTRUE(cond)) stop("검증 실패: ", msg, call. = FALSE); message("  ✓ ", msg) }
code <- read_config()$stock
message("1) 저장 모드 전체 실행 (", code, ")")
out <- file.path(tempdir(), "verify"); r1 <- run_brief(code, "snapshot", out_dir = out)
s <- r1$stock
ok(isTRUE(s$available) && length(s$prices$date) >= 65, "시세 수집·정제 후 65거래일 이상")
ok(all(diff(as.Date(s$prices$date)) > 0), "거래일 오름차순·중복 없음")
ok(all(s$prices$high >= s$prices$low & s$prices$close <= s$prices$high & s$prices$close >= s$prices$low), "OHLC 정합성")
message("2) 지표 독립 재계산")
p <- s$prices; n <- nrow(p)
mom <- 100 * (p$adj[n] / p$adj[n - 20] - 1)
ok(abs(mom - s$latest$momentum) < 1e-8, "20거래일 수익률 재계산 일치")
k <- if (is.finite(p$adj_m[n])) n else max(which(is.finite(p$adj_m)))
rel <- 100 * (p$adj[k] / p$adj[k - 20] - 1) - 100 * (p$adj_m[k] / p$adj_m[k - 20] - 1)
ok(abs(rel - s$latest$relative) < 1e-8, paste0("코스피 대비 상대수익률 재계산 일치 (", p$date[k], " 기준)"))
ok(s$latest$rsi >= 0 && s$latest$rsi <= 100, "RSI 0~100 범위")
ok(abs(s$latest$daily - 100 * (p$close[n] / p$close[n - 1] - 1)) < 1e-8, "전일 대비 등락률 일치")
toy <- data.frame(aopen = rep(100, 5), aopen_m = rep(200, 5), adj = c(100, 101, 103, 104, 110), adj_m = c(200, 203, 207, 205, 210))
ok(abs(outcome(toy, 1) - 5) < 1e-8 && is.na(outcome(toy, 2)), "백테스트 5거래일 성과 함수")
message("3) 재무제표")
st <- s$statements
if (!is.null(st)) {
  ok(nrow(st$rows) >= 20, "재무제표 계정 로드")
  bad <- st$rows; bad$current[bad$account == "자본총계" & bad$statement == "balance"] <- 1
  tmp <- tempfile(fileext = ".csv"); f <- read.csv(file.path("data/financials", paste0(code, "_statements.csv")), colClasses = "character", fileEncoding = "UTF-8")
  f$current[f$account == "자본총계"] <- "1"
  dir.create(file.path(tempdir(), "fin", "data", "financials"), recursive = TRUE, showWarnings = FALSE)
  write.csv(f, file.path(tempdir(), "fin", "data", "financials", paste0(code, "_statements.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  old <- setwd(file.path(tempdir(), "fin")); broken <- safe(statement_data(code)); setwd(old)
  ok(!broken$ok && grepl("항등식", broken$error), "자산≠부채+자본이면 실행 중단")
  fund_path <- file.path("data/snapshot", code, paste0(code, ".fund.json"))
  annual <- st$rows[st$rows$statement == "annual" & st$rows$account == "매출액", ]
  if (nrow(annual) && file.exists(fund_path)) {
    info <- read_json_file(fund_path)$financeInfo
    row <- Filter(function(x) identical(x$title, "매출액"), info$rowList)[[1]]
    year <- sub("년", "12", st$periods$annual$current)
    naver <- number(row$columns[[year]]$value)          # 억원
    ok(abs(naver - annual$current / 100) < 1, paste0("공시 연간 매출(", st$periods$annual$current, ")과 NAVER 연간 실적 일치: ", format(naver, big.mark = ","), "억원"))
  }
} else message("  · 이 종목은 재무제표 CSV 없음")
message("4) 해설 근거 번호")
ai <- r1$ai
ids <- unlist(lapply(s$research, function(g) vapply(g$items, function(x) x$id, "")))
cited <- unique(gsub("[^A-Z0-9]", "", unlist(regmatches(unlist(ai), gregexpr("\\[[NFORDC][0-9]+\\]", unlist(ai))))))
ok(all(cited %in% ids), paste0("해설 인용 ", length(cited), "개가 모두 수집 자료에 존재"))
if (is.null(ai$deep)) {
  ok(any(grepl(formatC(s$latest$close, format = "f", digits = 0, big.mark = ","), ai$summary, fixed = TRUE)), "규칙 기반 요약의 종가가 계산값과 일치")
} else {
  ok(identical(r1$data$ai$collected_at, r1$data$research_collected_at), "저장된 Gemini 분석이 같은 수집 시각의 자료와 짝을 이룸")
  ok(length(ai$deep$deep_qa) >= 5 && length(ai$deep$scenarios) == 3, "저장된 Gemini 분석 재현: 심층 질문·시나리오 포함")
}
message("4-1) Gemini 응답 검사 규칙 (가짜 응답, API 호출 없음)")
source("checks/ai_mock.R", encoding = "UTF-8")
g <- gemini_analysis(s, r1$data$macro, NULL, key = "test", models = "mock", generate = mock_generate)
ok(isTRUE(g$ok) && !is.null(g$reports[[code]]$deep), "응답 구조 검사 통과 시 분석 채택")
ok(length(g$audit$removed_sentences) == 2 && !grepl("999,999|70%", paste(unlist(g$reports), collapse = " ")), "자체 적정주가·확률 문장 제거")
ok("Z9" %in% g$audit$invalid_citations && !grepl("[Z9]", paste(unlist(g$reports), collapse = " "), fixed = TRUE), "존재하지 않는 근거 번호 제거")
ok("12345.6" %in% g$audit$unverified_numbers, "원자료에 없는 수치 표시")
ok(identical(vapply(g$reports[[code]]$deep$scenarios, function(x) x$name, ""), c("상승", "중립", "하락")), "시나리오 순서 정리")
empty <- function(...) list(ok = TRUE, value = list(briefing = list(headline = "x")))
ok(!isTRUE(gemini_analysis(s, r1$data$macro, NULL, key = "test", models = "mock", generate = empty)$ok), "필수 항목이 빠진 응답은 채택하지 않음")
ok(!isTRUE(gemini_analysis(s, NULL, NULL, key = "")$ok), "키가 없으면 요청하지 않음")
msg_ai <- compose_sms(s, g$reports[[code]], "u", as.Date(s$latest$date) + 1)
ok(grepl("AI: ", msg_ai) && !grepl("\\[P1\\]", msg_ai), "알림 문구에 AI 한 줄 결론(근거 번호 제외)")
message("5) 재현성: 같은 저장 자료로 두 번 실행하면 데이터가 같다")
r2 <- run_brief(code, "snapshot", out_dir = out)
strip <- function(d) { d$generated_at <- NULL; jsonlite::toJSON(d, auto_unbox = TRUE, digits = 10, null = "null", na = "null") }
ok(identical(strip(r1$data), strip(r2$data)), "두 실행 결과 동일")
html <- readLines(r1$path, encoding = "UTF-8", warn = FALSE)
ok(any(grepl('id="briefData"', html, fixed = TRUE)) && !any(grepl("__EXPLORER_", html)), "HTML 데이터 삽입")
ok(!any(grepl("GEMINI_API_KEY=|AIza", html)), "HTML에 키 문자열 없음")
message("6) 아침 알림 문구")
msg <- compose_sms(s, ai, "https://example.github.io/stockbrief/", as.Date(s$latest$date) + 1)
ok(grepl(s$name, msg) && grepl("example.github.io", msg) && grepl(format(as.Date(s$latest$date), "%m/%d"), msg), "종목명·기준일·링크 포함")
late <- compose_sms(s, ai, "u", as.Date(s$latest$date) + 10)
ok(grepl("마지막 거래일", late), "새 시세 없는 날은 마지막 거래일 표기")
logf <- tempfile(fileext = ".csv")
record_sms(code, Sys.Date(), "sent", "test", path = logf)
ok(already_sent(code, Sys.Date(), logf) && !already_sent(code, Sys.Date() - 1, logf), "같은 날 중복 생성 방지")
ok(mask_id("123456789") == "***6789", "로그에는 chat id 뒤 4자리만")
keep <- Sys.getenv(c("TELEGRAM_BOT_TOKEN", "TELEGRAM_CHAT_ID"))
Sys.unsetenv(names(keep)); old <- setwd(tempdir())
st <- deliver_message("시험", code, Sys.Date())
setwd(old); if (any(nzchar(keep))) do.call(Sys.setenv, as.list(keep[nzchar(keep)]))
ok(identical(st, "saved"), "발송 설정이 없으면 보내지 않고 문구만 저장")
message("7) 같은 이슈 묶기")
cl <- cluster_titles(c("삼성전자 DX 임원 연봉 동결", "삼성전자 DX부문 임원 연봉 동결 결정", "KB증권 목표주가 유지"))
ok(cl[1] == cl[2] && cl[1] != cl[3], "제목 유사도 묶음")
message("검증 통과")
