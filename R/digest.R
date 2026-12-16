# 키 없이 작동하는 해설 모듈.
# 1) extract_key_sentences: 확보한 원문에서 핵심 문장을 규칙으로 뽑는다(온라인 실행에서만).
# 2) compose_digest: 뽑은 문장과 계산 지표로 리포트 문단을 만든다(저장 모드도 같은 함수).
# 원문에 없는 숫자나 전망은 만들지 않는다. 모든 문장 뒤에 자료 번호를 붙인다.

split_sentences <- function(text) {
  if (!length(text) || is.na(text) || !nzchar(text)) return(character())
  text <- gsub("\\[PDF [0-9]+쪽\\]", " ", text)
  text <- gsub("[[:space:]]+", " ", text)
  # 한국어 문장 끝(…다. …음. …임. …됨.)과 일반 마침표 뒤에서 나눈다.
  parts <- unlist(strsplit(text, "(?<=[다음임됨요]\\.)\\s*|(?<=[.!?])\\s+(?=[가-힣A-Z\"‘'(\\[])|\\s*[•·▶■□◆○●ㆍ]\\s*", perl = TRUE))
  parts <- trimws(parts)
  boiler <- "기자|무단|전재|재배포|저작권|ⓒ|©|구독|Copyright|이메일|제보|사진=|\\[사진|▲|좋아요|댓글|로그인|본 자료는|투자 판단|Compliance|당사는|조사분석|고지|Analyst|RA |Tel\\.|자료:|Source:|주:|게재된 내용|제공시점|사전 제공|부당한 압력|법적 책임|투자자 자신|증빙|보유하고 있지|담당자|유가증권 발행|투자등급|최근 2년간|목표주가 변동|괴리율|본 조사|이 보고서|이 자료|당사|Disclaimer"
  sidebar <- "거래량\\(|지분율|시가총액|BPS|EPS\\(|PER\\(|배당수익률\\(|주요 주주|52주|상장주식|유동주식|베타|Key Data|현재주가|주가\\(|목표주가\\("
  keep <- nchar(parts) >= 18 & nchar(parts) <= 260 & !grepl(boiler, parts) & !grepl(sidebar, parts)
  # 표·차트에서 나온 글자 덩어리 제거: 한글 비율이 낮거나 숫자가 연달아 나열된 조각
  hangul <- nchar(gsub("[^가-힣]", "", parts))
  dense <- nchar(gsub("[[:space:]]", "", parts))
  digits <- nchar(gsub("[^0-9]", "", parts))
  keep <- keep & dense > 0 & hangul / pmax(dense, 1) >= 0.45 & digits / pmax(dense, 1) <= 0.25 &
    !grepl("([0-9][0-9,.]*%?\\s+){5,}", parts) & !grepl("×", parts, fixed = TRUE)
  parts[keep]
}
tokens <- function(x) {
  w <- unlist(regmatches(x, gregexpr("[가-힣A-Za-z]{2,}|[0-9][0-9,.]*%?", x)))
  setdiff(unique(w), c("삼성전자", "삼성", "SK하이닉스", "있다", "했다", "밝혔다", "것으로", "이라고", "있는", "대한", "위해"))
}
pick_sentences <- function(text, title = "", keys = NULL, n = 2L, complete = FALSE, early = 3L) {
  s <- split_sentences(text)
  if (complete && sum(grepl("[다음임됨]\\.?$", s)) >= n) s <- s[grepl("[다음임됨]\\.?$", s)]
  if (!length(s)) return(character())
  tt <- tokens(title)
  score <- vapply(seq_along(s), function(i) {
    tk <- tokens(s[i])
    overlap <- if (length(tt)) length(intersect(tk, tt)) / length(tt) else 0
    has_num <- grepl("[0-9]", s[i])
    key_hit <- if (length(keys)) sum(vapply(keys, function(k) grepl(k, s[i]), logical(1))) else 0
    2 * overlap + 0.6 * has_num + 0.8 * key_hit + 0.6 * (i <= early)
  }, numeric(1))
  top <- sort(order(score, decreasing = TRUE)[seq_len(min(n, length(s)))])
  s[top]
}
# PDF 본문 문장에 끼어든 차트 눈금·사이드바 숫자(단위 없는 숫자 토큰, 천주, p 지수값)를 지운다.
tidy_pdf_sentence <- function(x) {
  x <- gsub("\\(%\\)", " ", x)
  x <- gsub("(^|\\s)[0-9]{1,3}(,[0-9]{3})*\\s?억원(?=\\s)", "\\1", x, perl = TRUE)
  x <- gsub("(^|\\s)[0-9][0-9,]*(\\.[0-9]+)?(천주|p)?(?=\\s|$)", "\\1", x, perl = TRUE)
  x <- gsub("(^|\\s)[0-9]+(\\.[0-9]+)?%(?=\\s+[가-힣A-Za-z]{1,3}[가-힣])", "\\1", x, perl = TRUE)
  trimws(gsub("\\s{2,}", " ", x))
}
analyst_keys <- c("목표주가", "투자의견", "매수", "상향", "하향", "유지", "전망", "예상", "추정", "실적", "영업이익", "배당", "HBM", "메모리")
risk_keys <- c("리스크", "위험", "우려", "불확실", "둔화", "하락", "부진", "변수", "가정", "부담", "약세", "지연")
target_price <- function(text) {
  m <- regmatches(text, regexpr("목표\\s*주가[^0-9]{0,20}[0-9][0-9,]*\\s*만?\\s*원", text))
  if (!length(m)) return(NA_character_)
  num <- sub("^.*?([0-9][0-9,]*\\s*만?\\s*원)$", "\\1", m, perl = TRUE)
  gsub("\\s+", "", num)
}
opinion <- function(text) {
  pats <- c("(투자의견|의견)\\s*[:：]?\\s*['‘\"]?(매수|Buy|BUY|Strong Buy|중립|Hold|HOLD|Outperform|Trading Buy|매도)",
            "\\b(BUY|Buy|HOLD|Hold|Outperform|Trading Buy)\\s*[(（]\\s*(Maintain|유지|상향|하향|신규|Upgrade|Downgrade)",
            "\\b(BUY|Buy|매수)\\s*(유지|상향|하향|신규)")
  for (p in pats) {
    m <- regmatches(text, regexpr(p, text, perl = TRUE))
    if (length(m)) {
      w <- regmatches(m, regexpr("Strong Buy|Trading Buy|Outperform|BUY|Buy|HOLD|Hold|매수|중립|매도", m))
      return(toupper(w[1]))
    }
  }
  NA_character_
}
# 온라인 실행: 본문 → 핵심 문장. 본문 원문 자체는 저장하거나 공개하지 않는다.
extract_key_sentences <- function(stocks) {
  lapply(stocks, function(stock) {
    if (is.null(stock$research)) return(stock)
    for (category in names(stock$research)) {
      group <- stock$research[[category]]
      group$items <- lapply(group$items, function(row) {
        body <- row$body_text
        if (isTRUE(row$body_ok) && is.character(body) && nzchar(body)) {
          if (category == "analyst") {
            # 리포트 첫 장(요약 페이지)에 결론이 모이므로 앞부분 문장에 가중치를 둔다.
            row$key_sentences <- pick_sentences(body, row$title, analyst_keys, 2L, complete = TRUE, early = 12L)
            risk <- pick_sentences(body, "", risk_keys, 3L, complete = TRUE, early = 0L)
            risk <- risk[grepl(paste(risk_keys, collapse = "|"), risk)]
            row$risk_sentences <- head(setdiff(risk, row$key_sentences), 1)
            row$key_sentences <- tidy_pdf_sentence(row$key_sentences)
            row$risk_sentences <- tidy_pdf_sentence(row$risk_sentences)
            row$target_price <- target_price(body)
            row$opinion <- opinion(body)
          } else if (category %in% c("community", "dc")) {
            row$key_sentences <- substr(trimws(gsub("[[:space:]]+", " ", body)), 1, 160)
          } else {
            row$key_sentences <- pick_sentences(body, row$title, NULL, 2L)
          }
          row$body_chars <- nchar(body)
        }
        row$body_text <- NULL
        row
      })
      stock$research[[category]] <- group
    }
    stock
  })
}

# ---- 문단 구성 ----
cite <- function(ids) paste0("[", ids, "]", collapse = "")
won <- function(x) paste0(formatC(x, format = "f", digits = 0, big.mark = ","), "원")
signed_pct <- function(x, unit = "%") ifelse(is.finite(x), paste0(ifelse(x > 0, "+", ""), formatC(x, format = "f", digits = 2), unit), "자료 없음")
# 제목 토큰의 자카드 유사도로 같은 이슈를 묶는다.
cluster_titles <- function(titles, threshold = 0.3) {
  # 단일 연결 군집: 두 제목의 토큰 자카드 유사도가 기준 이상이면 같은 이슈로 잇고, 이어진 묶음 전체를 한 이슈로 본다.
  tk <- lapply(titles, tokens)
  n <- length(titles); parent <- seq_len(n)
  find <- function(i) { while (parent[i] != i) i <- parent[i]; i }
  if (n > 1) for (i in 1:(n - 1)) for (j in (i + 1):n) {
    u <- length(union(tk[[i]], tk[[j]]))
    if (u && length(intersect(tk[[i]], tk[[j]])) / u >= threshold) {
      ri <- find(i); rj <- find(j)
      if (ri != rj) parent[max(ri, rj)] <- min(ri, rj)
    }
  }
  roots <- vapply(seq_len(n), find, integer(1))
  match(roots, unique(roots))
}
pos_terms <- c("반등", "바닥", "저점", "매수", "줍줍", "배당", "저평가", "기회", "상승", "회복", "존버", "가즈아",
               "사세요", "사도", "괜찮", "수익", "오르", "올라", "저렴", "매집", "돌아섰", "축하", "대박", "탈환")
neg_terms <- c("하락", "손절", "탈출", "고점", "물렸", "떡락", "폭락", "매도", "적자", "공포", "사지마", "비싸", "조롱",
               "손실", "리스크", "반토막", "죽을", "악재", "시레기", "내려", "공매", "망했")
community_lexicon <- data.frame(term = c(pos_terms, neg_terms), weight = c(rep(1, length(pos_terms)), rep(-1, length(neg_terms))))
community_relevance <- "삼성|삼전|하이닉스|하닉|반도체|메모리|HBM|주가|주식|매수|매도|외국인|외인|기관|배당|실적|공매도|목표|평단|수급|코스피|시총|손절|익절|물타|존버|상승|하락|반등|저점|고점|사세요|사지|팔"
stance <- function(text) {
  hits <- vapply(community_lexicon$term, function(t) grepl(t, text, fixed = TRUE), logical(1))
  s <- sum(community_lexicon$weight[hits])
  if (s > 0) "긍정" else if (s < 0) "부정" else "중립"
}
community_topics_def <- list(
  "배당·주주환원" = "배당|자사주|환원|소각",
  "메모리·HBM 업황" = "메모리|HBM|D램|DRAM|디램|낸드|반도체",
  "수급(외국인·기관)" = "외국인|외인|기관|개인|수급|매도세|공매도",
  "실적·사업부" = "실적|영업이익|적자|흑자|어닝|DX|파운드리|가전|모바일",
  "주가 수준·바닥론" = "바닥|저점|고점|반토막|목표가|PER|PBR|평단")

compose_digest <- function(stock) {
  q <- stock$latest; r <- stock$research; f <- stock$finance
  ids <- function(cat) vapply(r[[cat]]$items, function(x) x$id, "")
  read_rows <- function(cat) Filter(function(x) length(x$key_sentences) > 0, r[[cat]]$items)
  out <- list()
  # 시장 요약: 계산 지표만 사용
  out$summary <- paste0(stock$name, "의 ", q$date, " 종가는 ", won(q$close), "로 전일 대비 ", signed_pct(q$daily),
    " 움직였다. 최근 20거래일 수익률은 ", signed_pct(q$momentum), ", 같은 기간 코스피 대비 ", signed_pct(q$relative, "%p"), if (!is.null(q$market_date)) paste0("(지수 결측으로 ", q$market_date, " 기준)") else "",
    ", 업종 ETF 대비 ", signed_pct(q$industry, "%p"), "다. 당일 등락과 20거래일 흐름은 기간이 다르므로 함께 비교해야 한다.")
  out$valuation <- paste0("RSI14는 ", formatC(q$rsi, format = "f", digits = 1), ", EMA12(", won(q$ema12), ")는 EMA26(", won(q$ema26), ")보다 ",
    ifelse(q$ema12 >= q$ema26, "위", "아래"), "에 있다. 20일 연율화 변동성은 ", formatC(q$volatility, format = "f", digits = 1),
    "%, 60일 최대낙폭은 ", formatC(q$mdd, format = "f", digits = 1), "%다.",
    if (!is.null(f)) paste0(" 연간 결산(", f$period, ") 기준 PER ", formatC(f$per, format = "f", digits = 2), "배, PBR ",
      formatC(f$pbr, format = "f", digits = 2), "배, ROE ", formatC(f$roe, format = "f", digits = 2), "%다.") else "")
  # 기사: 같은 이슈 묶음별 대표 기사와 확인한 본문 문장
  press <- r$press$items
  if (length(press)) {
    parts <- vapply(press[seq_len(min(4, length(press)))], function(x) {
      lead <- if (length(x$key_sentences)) x$key_sentences[1] else x$title
      extra <- if (isTRUE(x$cluster_size > 1)) paste0(" (같은 이슈 기사 ", x$cluster_size, "건)") else ""
      paste0(sub("[.]?$", ".", lead), extra, " ", cite(x$id))
    }, "")
    body_n <- sum(vapply(press, function(x) length(x$key_sentences) > 0, logical(1)))
    out$news <- paste0(paste(parts, collapse = " "), " (본문 확인 ", body_n, "/", length(press), "건, 나머지는 제목 기준)")
  } else out$news <- "확보한 기사 없음"
  # 증권사
  an <- read_rows("analyst")
  out$analyst_items <- lapply(an, function(x) {
    head_bits <- c(if (!is.na(x$opinion %||% NA)) paste0("투자의견 ", x$opinion), if (!is.na(x$target_price %||% NA)) paste0("목표주가 ", x$target_price))
    list(id = x$id,
         summary = paste0(if (length(head_bits)) paste0(paste(head_bits, collapse = " · "), ". ") else "", paste(x$key_sentences, collapse = " ")),
         risk = if (length(x$risk_sentences)) paste(x$risk_sentences, collapse = " ") else "확인한 본문에서 위험 요인을 따로 서술한 문장을 찾지 못함")
  })
  out$analyst <- if (length(an)) paste(vapply(an, function(x) paste0(x$source, "(", x$published, ")은 ",
      sub("[.]?$", ".", x$key_sentences[1]), " ", cite(x$id)), ""), collapse = " ") else "분석 가능한 리포트 본문 없음"
  # 커뮤니티: 논점별 게시글 수와 긍정·부정 비율
  posts_all <- c(read_rows("community"), read_rows("dc"))
  # 종목·시장과 무관한 잡담은 분류에서 뺀다(건수는 밝힘).
  relevant_pat <- paste0(community_relevance, "|", gsub("[()]", "", stock$name))
  relevant <- vapply(posts_all, function(x) grepl(relevant_pat, paste(x$title, paste(x$key_sentences, collapse = " "))), logical(1))
  posts <- posts_all[relevant]
  off_topic <- sum(!relevant)
  if (length(posts)) {
    texts <- vapply(posts, function(x) paste(x$title, paste(x$key_sentences, collapse = " ")), "")
    st <- vapply(texts, stance, "")
    pid <- vapply(posts, function(x) x$id, "")
    topics <- list()
    for (name in names(community_topics_def)) {
      hit <- grepl(community_topics_def[[name]], texts)
      if (sum(hit) < 1) next
      tab <- table(factor(st[hit], c("긍정", "부정", "중립")))
      major <- names(which.max(tab[c("긍정", "부정")]))
      if (tab[["긍정"]] == tab[["부정"]]) major <- "중립"
      minor <- if (major == "긍정") "부정" else if (major == "부정") "긍정" else NA
      major_ids <- pid[hit & st == (if (major == "중립") st else major)]
      if (major == "중립") major_ids <- pid[hit]
      ex <- posts[[match(major_ids[1], pid)]]
      quote <- substr(paste(ex$key_sentences, collapse = " "), 1, 70)
      topics[[length(topics) + 1L]] <- list(title = name,
        prevailing = paste0(sum(hit), "건 중 긍정 ", tab[["긍정"]], " · 부정 ", tab[["부정"]], " · 중립 ", tab[["중립"]],
          "건. 예: \"", quote, "\" ", cite(head(major_ids, 3))),
        counter = if (!is.na(minor) && any(hit & st == minor)) paste0("반대 쪽 글 ", sum(hit & st == minor), "건 ",
          cite(head(pid[hit & st == minor], 3))) else "수집 글에서 별도 반론 확인 안 됨")
    }
    topics <- head(topics[order(-vapply(topics, function(t) as.numeric(sub("건.*", "", t$prevailing)), numeric(1)))], 4)
    out$community_topics <- topics
    tab_all <- table(factor(st, c("긍정", "부정", "중립")))
    nv <- sum(vapply(posts, function(x) startsWith(x$id, "C"), logical(1)))
    out$community <- paste0("본문을 확인한 게시글 ", length(posts_all), "건 중 종목·시장 관련 ", length(posts), "건(네이버 ", nv, " · 디시 ", length(posts) - nv,
      ", 무관한 잡담 ", off_topic, "건 제외)을 사전 기반으로 분류하면 긍정 ", tab_all[["긍정"]], ", 부정 ", tab_all[["부정"]], ", 중립 ", tab_all[["중립"]], "건이다. ",
      "표본이 작고 사전 분류라 여론으로 단정할 수 없다. ", cite(head(pid, 4)))
  } else {
    out$community <- "분석 가능한 게시글 본문 없음"
    out$community_topics <- list()
  }
  # 해외·회사 자료: 제목 범위
  fo <- r$foreign$items
  out$foreign <- if (length(fo)) paste0("영어권 검색 제목 ", length(fo), "건을 확보했다(본문 미확인). 최근 제목: ",
    fo[[1]]$title, " ", cite(fo[[1]]$id)) else "확보한 해외 기사 없음"
  of <- r$official$items
  out$management <- if (length(of)) paste0("회사 도메인 검색 제목 ", length(of), "건. 최근: ", of[[1]]$title, " ", cite(of[[1]]$id)) else "회사 도메인 자료 없음"
  # 다음 확인: 자료 간 대조
  w <- character()
  if (length(an) >= 2) {
    tp <- Filter(function(x) !is.na(x$target_price %||% NA), an)
    if (length(tp) >= 2) w <- c(w, paste0("증권사 목표주가가 ", paste(vapply(tp, function(x) paste0(x$source, " ", x$target_price), ""), collapse = ", "),
      "로 갈린다. 각 리포트의 가격·수요 가정을 대조할 것. ", cite(vapply(tp, function(x) x$id, ""))))
  }
  if (length(press)) w <- c(w, paste0("가장 많이 반복된 이슈는 '", press[[1]]$title, "'다. 후속 공시나 회사 발표로 확인할 것. ", cite(press[[1]]$id)))
  if (isTRUE(q$volume_ratio > 1.5)) w <- c(w, paste0("거래량이 직전 20일 평균의 ", formatC(q$volume_ratio, format = "f", digits = 2), "배로 늘었다. 다음 거래일에도 이어지는지 확인."))
  out$watch <- if (length(w)) paste(w, collapse = " ") else "자료 간 대조할 항목 없음"
  out
}
`%||%` <- function(a, b) if (is.null(a)) b else a
digest_batch <- function(stocks) {
  avail <- Filter(function(s) isTRUE(s$available), stocks)
  reports <- setNames(lapply(avail, compose_digest), vapply(avail, function(s) s$code, ""))
  list(ok = length(reports) > 0, status = "규칙 기반 해설 (API 키 없음 · 원문 핵심 문장 추출)", provider = "R 규칙 기반 해설",
       market = "", reports = reports)
}
