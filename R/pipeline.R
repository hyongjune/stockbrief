# 한 종목: 수집 → 전처리 → 지표 → 해설 → HTML. 저장/온라인 모드가 같은 경로를 탄다.
read_json_file <- function(path) json(paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n"))
write_json_file <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(enc2utf8(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, na = "null", null = "null", digits = 12, pretty = TRUE))),
             path, useBytes = TRUE)
}
run_brief <- function(code = NULL, mode = Sys.getenv("BRIEF_MODE", "snapshot"), out_dir = "output") {
  mode <- match.arg(mode, c("snapshot", "live"))
  cfg <- read_config()
  stock <- choose_stock(watchlist(), code, cfg)
  code <- stock$code
  snap <- file.path("data/snapshot", code)
  snapshot_dir <<- snap
  log_step <- function(...) message(format(Sys.time(), "%H:%M:%S", tz = kst), " ", ...)
  log_step("[1/5] 수집 · ", stock$name, " (", code, ") · ", mode, " 모드")
  meta_path <- file.path(snap, "meta.json")
  saved_meta <- if (file.exists(meta_path)) read_json_file(meta_path) else NULL
  if (!is.null(saved_meta)) snapshot_time <<- as.POSIXct(saved_meta$collected_at, tz = kst)
  fallback_note <- NULL
  if (mode == "snapshot") {
    if (is.null(saved_meta)) stop("저장 자료가 없습니다: ", snap, " (먼저 온라인 모드로 한 번 실행)")
    now <- snapshot_time
    stocks <- collect_all(stock, "snapshot", now)
    ev <- read_json_file(file.path(snap, "evidence.json"))
    stocks[[1]]$research <- ev$research
    macro <- saved_meta$macro
  } else {
    now <- Sys.time()
    tmp <- file.path(tempdir(), paste0("archive_", code))
    unlink(tmp, recursive = TRUE)
    archive_dir <<- tmp
    stocks <- collect_all(stock, "live", now)
    if (!identical(stocks[[1]]$mode, "live")) fallback_note <- "온라인 시세 수집 실패: 저장 시세 사용"
    log_step("[2/5] 기사·리포트·커뮤니티 목록과 원문 수집")
    stocks <- collect_evidence(stocks, now)
    macro <- macro_indicators(now)
    stocks <- collect_bodies(stocks)
    archive_dir <<- ""
  }
  stocks[[1]]$macro <- macro
  log_step("[3/5] 재무제표 연결·검증")
  st <- safe(statement_data(code))
  stocks[[1]]$statements <- if (st$ok) st$value else NULL
  if (!st$ok) stocks[[1]]$issues <- c(stocks[[1]]$issues, paste("재무제표:", st$error))
  log_step("[4/5] 해설 생성")
  ai <- NULL
  ai_note <- NULL
  if (mode == "live" && isTRUE(stocks[[1]]$available)) {
    if (load_gemini_env(getwd())) {
      prev <- previous_ai(code, day_of(now))
      g <- safe(gemini_analysis(stocks[[1]], macro, prev))
      if (g$ok && isTRUE(g$value$ok)) ai <- g$value
      else ai_note <- if (g$ok) g$value$status else paste("Gemini 분석 오류:", g$error)
    } else ai_note <- "API 키 미설정 (GitHub Secrets의 GEMINI_API_KEY 또는 .Renviron)"
    if (!is.null(ai_note)) message(ai_note, " → 규칙 기반 해설 사용")
  } else if (mode == "snapshot") {
    ai <- load_ai(code, timestamp(now))
    # 저장된 분석이 없고 키가 있으면 저장 자료(본문 핵심 문장·계산 지표)로 한 번 분석해 저장한다.
    # 이후 같은 저장 자료로 실행하면 키 없이 이 분석을 재현한다.
    if (is.null(ai) && isTRUE(stocks[[1]]$available) && Sys.getenv("BRIEF_NO_AI") != "1" && ask_gemini_key(getwd())) {
      prev <- previous_ai(code, day_of(now))
      g <- safe(gemini_analysis(stocks[[1]], macro, prev))
      if (g$ok && isTRUE(g$value$ok)) {
        ai <- g$value
        ai$status <- paste0(ai$status, " · 저장 자료(본문 핵심 문장) 기준 분석")
        save_ai(ai, code, timestamp(now), stocks[[1]]$latest$date, day_of(now))
      } else ai_note <- if (g$ok) g$value$status else paste("Gemini 분석 오류:", g$error)
    }
  }
  if (mode == "live") {
    stocks <- extract_key_sentences(stocks)
    if (isTRUE(stocks[[1]]$available)) {
      # 다음 저장 모드 재현용: 원응답 + 핵심 문장(본문 전문은 저장하지 않음)
      files <- list.files(tmp, full.names = TRUE)
      dir.create(snap, recursive = TRUE, showWarnings = FALSE)
      if (length(files)) file.copy(files, snap, overwrite = TRUE)
      write_json_file(list(code = code, research = stocks[[1]]$research), file.path(snap, "evidence.json"))
      write_json_file(list(code = code, collected_at = timestamp(now), macro = macro,
                           note = "온라인 실행 원응답. 기사·리포트·게시글은 본문 대신 추출한 핵심 문장만 저장"), meta_path)
      # AI 분석은 같은 수집 시각의 자료와 짝으로 저장한다. 실패한 날은 지난 분석을 지워 자료와 어긋나지 않게 한다.
      if (!is.null(ai)) save_ai(ai, code, timestamp(now), stocks[[1]]$latest$date, day_of(now))
      else if (file.exists(ai_path(code))) file.remove(ai_path(code))
    }
  }
  if (is.null(ai)) {
    ai <- digest_batch(stocks)
    if (!is.null(ai_note)) ai$status <- paste0("규칙 기반 해설 (Gemini 미사용: ", ai_note, ")")
    else if (mode == "snapshot") ai$status <- "규칙 기반 해설 (저장된 Gemini 분석 없음)"
  }
  if (!is.null(fallback_note)) stocks[[1]]$issues <- c(stocks[[1]]$issues, fallback_note)
  log_step("[5/5] HTML·검증표 저장")
  data <- list(version = "7.0", requested_mode = mode, generated_at = timestamp(if (mode == "snapshot") Sys.time() else now),
               research_collected_at = timestamp(now), data_mode = mode, macro = macro, stocks = stocks, ai = ai,
               build = "R 파이프라인 · 한 종목 실행", single = TRUE)
  dir.create(out_dir, showWarnings = FALSE)
  html <- write_explorer(data, file.path(out_dir, paste0("StockBrief_", code, ".html")))
  s <- stocks[[1]]
  if (isTRUE(s$available)) {
    a <- s$audit
    audit <- data.frame(항목 = c("종목 시세", "코스피 시세", "업종 ETF 시세", "종목 거래일 기준 코스피 결합", "재무 지표", "재무제표 검증", "뉴스 RSS"),
      입력 = c(a$stock$raw, a$market$raw, a$sector$raw, a$stock$valid, NA, if (st$ok) nrow(st$value$rows) else NA, NA),
      제외 = c(a$stock$invalid + a$stock$cutoff, a$market$invalid + a$market$cutoff, a$sector$invalid + a$sector$cutoff,
             sum(!is.finite(s$prices$adj_m)), a$finance_missing, 0, NA),
      사용 = c(a$stock$valid, a$market$valid, a$sector$valid, a$common, NA, if (st$ok) nrow(st$value$rows) else NA, NA),
      규칙 = c("기준시각 이후·결측·OHLC 불일치·음수 거래량·중복 거래일 제외", "같은 규칙", "같은 규칙, 결측은 NA로 결합",
             "종목 거래일에 왼쪽 결합 · 지수 결측일은 시장 비교만 NA(제외 열 = 지수 결측일 수)", "연간 확정치만 사용", if (st$ok) paste(st$value$checks, collapse = " / ") else st$error,
             if (isTRUE(a$news_ok)) "최근 7일·유효 링크·중복 제목 제외" else "조회 실패"), check.names = FALSE)
    research_rows <- do.call(rbind, lapply(names(s$research), function(k) {
      items <- s$research[[k]]$items
      data.frame(항목 = paste0("자료:", k), 입력 = length(items),
        제외 = NA, 사용 = sum(vapply(items, function(x) length(x$key_sentences) > 0, logical(1))),
        규칙 = paste0("본문 핵심 문장 확보 건수 / ", s$research[[k]]$status), check.names = FALSE)
    }))
    if (!is.null(research_rows)) audit <- rbind(audit, research_rows)
    write.csv(audit, file.path(out_dir, paste0(code, "_검증.csv")), row.names = FALSE, fileEncoding = "UTF-8")
    p <- s$prices
    write.csv(p, file.path(out_dir, paste0(code, "_일별지표.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  }
  log_step("완료: ", html)
  invisible(list(path = html, data = data, stock = s, ai = ai$reports[[code]], cfg = cfg))
}
