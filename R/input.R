# 공급자별 응답을 같은 구조로 바꾼다. 키는 환경변수에서만 읽는다.
watchlist <- function() {
  w <- read.csv("data/watchlist.csv", colClasses="character", fileEncoding="UTF-8", na.strings=c("","NA"))
  if (!"code" %in% names(w) || any(is.na(w$code)) || any(!grepl("^[0-9]{6}$",w$code)) || anyDuplicated(w$code)) stop("관심종목 CSV 코드 오류")
  defaults <- list(name=w$code,ticker=paste0(w$code,".KS"),benchmark=rep("^KS11",nrow(w)),sector=rep(NA_character_,nrow(w)),sector_name=rep("업종 미지정",nrow(w)))
  for (k in names(defaults)) {
    if (!k %in% names(w)) w[[k]] <- defaults[[k]]
    else { ix <- is.na(w[[k]]) | !nzchar(w[[k]]); w[[k]][ix] <- defaults[[k]][ix] }
  }
  w
}
kst <- "Asia/Seoul"
day_of <- function(time) as.Date(format(time, "%Y-%m-%d", tz = kst))
timestamp <- function(time) format(time, "%Y-%m-%d %H:%M:%S", tz = kst)
number <- function(x) suppressWarnings(as.numeric(gsub(",", "", x, fixed = TRUE)))
json <- function(txt) jsonlite::fromJSON(txt, simplifyVector = FALSE)
request_text <- function(url) {
  req <- httr2::request(url) |>
    httr2::req_user_agent("Mozilla/5.0 StockBrief course project") |>
    httr2::req_timeout(15) |>
    httr2::req_retry(max_tries = 2)
  httr2::resp_body_string(httr2::req_perform(req), encoding = "UTF-8")
}
# 저장 모드는 data/snapshot/<종목코드>/ 의 원자료를 읽는다.
# 온라인 모드는 받은 원응답을 archive_dir에 그대로 남겨 다음 저장 모드 실행에 쓴다.
snapshot_dir <- "data/snapshot"
archive_dir <- ""
read_input <- function(mode, file, url) {
  if (mode == "snapshot") {
    path <- file.path(snapshot_dir,file)
    if(!file.exists(path))stop(paste("저장 자료 없음:",path))
    return(paste(readLines(path,encoding="UTF-8",warn=FALSE),collapse="\n"))
  }
  txt <- request_text(url)
  if (nzchar(archive_dir)) {
    dir.create(archive_dir, recursive = TRUE, showWarnings = FALSE)
    writeLines(enc2utf8(txt), file.path(archive_dir, file), useBytes = TRUE)
  }
  txt
}
price_data <- function(symbol, mode, time, file) {
  url <- paste0("https://query1.finance.yahoo.com/v8/finance/chart/", utils::URLencode(symbol,
    reserved = TRUE), "?range=2y&interval=1d")
  obj <- json(read_input(mode, file, url))$chart$result[[1]]
  if (!identical(obj$meta$symbol, symbol))
    stop("시세 종목 식별자가 일치하지 않습니다.")
  date <- as.Date(format(as.POSIXct(unlist(obj$timestamp), origin = "1970-01-01", tz = "UTC"),
    tz = kst, format="%Y-%m-%d"))
  numvec <- function(x) vapply(x, function(v) if (is.null(v))
    NA_real_ else as.numeric(v), numeric(1))
  q <- obj$indicators$quote[[1]]
  p <- data.frame(date, open = numvec(q$open), close = numvec(q$close), high = numvec(q$high), low = numvec(q$low), volume = numvec(q$volume),
    adj = numvec(obj$indicators$adjclose[[1]]$adjclose))
  raw_count <- nrow(p)
  p <- p[!is.na(p$date) & p$date <= day_of(time) - as.integer(format(time, "%H%M", tz = kst) < "1615"), ]
  cutoff_removed <- raw_count-nrow(p)
  valid <- complete.cases(p) & apply(p[setdiff(names(p),"date")],1,function(v) all(is.finite(v))) & p$close > 0 & p$open > 0 & p$adj > 0 & p$volume >= 0 & p$high >= p$low & p$low > 0 & p$close >= p$low & p$close <= p$high & p$open >= p$low & p$open <= p$high & !duplicated(p$date)
  removed <- sum(!valid)
  p <- p[valid, ]
  p <- p[order(p$date), ]
  if (nrow(p) < 65)
    stop("유효한 거래일이 65일 미만입니다.")
  p$aopen <- p$open * p$adj/p$close
  attr(p, "removed") <- removed
  attr(p, "cutoff_removed") <- cutoff_removed
  attr(p, "raw_count") <- raw_count
  attr(p, "security_name") <- if(!is.null(obj$meta$shortName))obj$meta$shortName else obj$meta$longName
  p
}
financials <- function(code, mode) {
  url <- paste0("https://m.stock.naver.com/api/stock/", code, "/finance/annual")
  info <- json(read_input(mode, paste0(code, ".fund.json"), url))$financeInfo
  keys <- sort(vapply(Filter(function(x) identical(x$isConsensus, "N"), info$trTitleList),
    function(x) x$key, ""))
  if (length(keys) < 2)
    stop("확정 연간 실적 부족")
  getv <- function(name, k) {
    row <- Filter(function(x) identical(x$title, name), info$rowList)
    if (!length(row))
      return(NA_real_)
    v <- row[[1]]$columns[[k]]$value
    if (is.null(v))
      NA_real_ else number(v)
  }
  a <- tail(keys, 1)
  b <- tail(keys, 2)[1]
  revenue <- getv("매출액", a)
  previous <- getv("매출액", b)
  data.frame(period = a, growth = if (is.finite(previous) && previous > 0)
    100 * (revenue/previous - 1) else NA_real_, margin = getv("영업이익률", a), roe = getv("ROE", a), per = getv("PER",
    a), pbr = getv("PBR", a))
}
news_feed <- function(stock, mode, time) {
  query <- if(stock$code=="035420") "NAVER OR 네이버" else stock$name
  url <- paste0("https://news.google.com/rss/search?q=", utils::URLencode(query, reserved = TRUE),
    "&hl=ko&gl=KR&ceid=KR:ko")
  root <- xml2::read_xml(read_input(mode, paste0(stock$code, ".news.xml"), url))
  items <- xml2::xml_find_all(root, "//item")
  field <- function(tag) xml2::xml_text(xml2::xml_find_first(items, tag))
  dates <- sub("^[A-Za-z]+, ", "", field("pubDate"))
  for (i in 1:12) dates <- sub(month.abb[i], sprintf("%02d", i), dates, fixed = TRUE)
  ts <- as.POSIXct(dates, format = "%d %m %Y %H:%M:%S GMT", tz = "UTC")
  attr(ts, "tzone") <- kst
  n <- data.frame(title = field("title"), source = field("source"), url = field("link"),
    published = ts)
  n <- n[!is.na(ts) & ts <= time & ts >= time - 7 * 86400 & grepl("^https?://", n$url),
    ]
  # NAVER를 플랫폼 출처명으로만 포함하는 기사 제외. 회사명 등장만으로 관련성 확정은 아님.
  if(stock$code=="035420" && nrow(n)) {
    headline <- vapply(seq_len(nrow(n)),function(i) {
      suffix <- paste0(" - ",n$source[i])
      v <- n$title[i]
      if(!is.na(suffix) && endsWith(v,suffix)) v <- substr(v,1,nchar(v)-nchar(suffix))
      sub("[[:space:]]*[:：][[:space:]]*네이버[[:space:]]*블로그[[:space:]]*$","",v)
    },"")
    n <- n[grepl("NAVER|네이버",headline,ignore.case=TRUE),]
  }
  n <- n[order(n$published, decreasing = TRUE), ]
  key <- gsub("[[:punct:][:space:]]", "", sub(" - [^-]+$", "", n$title))
  n <- n[!duplicated(key) & !duplicated(n$url), ]
  # 지난 24시간 기사 수와 앞선 6일간 일평균. RSS 검색 표본 안에서만 비교.
  count <- sum(n$published >= time - 86400)
  prev <- (nrow(n) - count)/6
  corpus <- n
  n <- head(n[n$published >= time - 86400, ], 5)
  positive <- "증가|개선|호조|흑자전환|돌파|상승|급등|수주|상향"
  negative <- "감소|악화|부진|적자전환|하락|급락|하향|손실|리콜"
  n$tone <- as.integer(grepl(positive, n$title)) - as.integer(grepl(negative, n$title))
  n$id <- if (nrow(n))
    paste0("N", seq_len(nrow(n))) else character()
  attr(n, "corpus") <- corpus
  attr(n, "surge") <- prev >= 1 && count >= 2 * prev
  n
}
