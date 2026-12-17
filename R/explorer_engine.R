# 기존 V2의 분석 함수와 신호 임곗값을 재사용한다.
fmt <- function(x,n=2) ifelse(is.finite(x), formatC(x,format="f",digits=n,big.mark=","),"자료 없음")
safe <- function(expr) tryCatch(list(ok=TRUE,value=force(expr),error=NULL),
  error=function(e) list(ok=FALSE,value=NULL,error=conditionMessage(e)))
snapshot_time <- as.POSIXct("2026-11-27 16:39:00",tz=kst)
price_cache <- new.env(parent=emptyenv())
get_prices <- function(symbol,mode,now) {
  if (is.na(symbol) || !nzchar(symbol)) stop("벤치마크 미지정")
  key <- paste(mode,symbol,sep=":")
  if (!exists(key,price_cache,inherits=FALSE)) {
    file <- if (symbol=="^KS11") "market.json" else paste0(sub("[.].*","",symbol),".price.json")
    ans <- safe(price_data(symbol,mode,now,file))
    assign(key,ans,price_cache)
  }
  ans <- get(key,price_cache,inherits=FALSE)
  if(!ans$ok) stop(ans$error,call.=FALSE)
  ans$value
}
null_audit <- function(p) {
  if (is.null(p)) return(list(raw=NA_integer_,invalid=NA_integer_,cutoff=NA_integer_,valid=NA_integer_))
  list(raw=attr(p,"raw_count"),invalid=attr(p,"removed"),cutoff=attr(p,"cutoff_removed"),valid=nrow(p))
}
collect_stock <- function(stock,mode,now) {
  m <- get_prices(stock$benchmark,mode,now)
  p <- get_prices(stock$ticker,mode,now)
  if(identical(stock$name,stock$code) && length(attr(p,"security_name"))==1L && nzchar(attr(p,"security_name")))stock$name <- attr(p,"security_name")
  sec <- safe(get_prices(stock$sector,mode,now))
  s <- if(sec$ok) sec$value else data.frame(date=as.Date(character()),adj=numeric())
  x <- metrics(p,m,s)
  stale <- tail(x$date,1)<max(m$date) || day_of(now)-tail(x$date,1)>5
  f <- safe(financials(stock$code,mode))
  n <- safe(news_feed(stock,mode,now))
  row <- tail(x,1)
  if (!is.finite(row$relative) && any(is.finite(x$relative))) {
    j <- tail(which(is.finite(x$relative)),1); row$relative <- x$relative[j]; row$industry <- x$industry[j]
  }
  scores <- model_scores(row,f$value,n$value)
  scores[!is.finite(scores)] <- NA_real_
  if(stale) scores[] <- NA_real_
  x$ma20_raw <- roll(x$close,20,mean)
  x$ma60_raw <- roll(x$close,60,mean)
  x$ema12 <- ema(x$adj,12)
  x$ema26 <- ema(x$adj,26)
  x$daily <- 100*(x$close/lag_n(x$close)-1)
  x$daily_change <- x$close-lag_n(x$close)
  bt <- backtest(x)
  stats <- summarise_scores(bt)
  tail20 <- tail(x,20)
  hi <- max(tail20$high); lo <- min(tail20$low)
  pivot <- (hi+lo+row$close)/3
  latest <- as.list(tail(x[c("date","close","daily","daily_change","rsi","ema12","ema26","macd","momentum","relative","industry","volatility","mdd","volume_ratio","A")],1))
  latest$date <- as.character(latest$date)
  # 마지막 거래일에 지수 값이 없으면 시장 대비 지표는 직전 공통 거래일 값으로 표시하고 그 날짜를 밝힌다.
  market_note <- NULL
  for (k in c("relative","industry")) if (!is.finite(latest[[k]])) {
    ok_rows <- which(is.finite(x[[k]]))
    if (length(ok_rows)) {
      latest[[k]] <- x[[k]][tail(ok_rows,1)]
      latest$market_date <- as.character(x$date[tail(ok_rows,1)])
    }
  }
  if (!is.null(latest$market_date)) market_note <- paste0("코스피·업종 ",latest$date," 값 결측(Yahoo) → 시장 대비 지표는 ",latest$market_date," 기준")
  articles <- n$value
  if(!is.null(articles)) articles$published <- timestamp(articles$published)
  prices <- x[c("date","close","open","high","low","volume","adj","adj_m","sector_adj","daily","ma20_raw","ma60_raw")]
  prices$date <- as.character(prices$date)
  prices[] <- lapply(prices,function(v) {if(is.numeric(v)) v[!is.finite(v)] <- NA_real_;v})
  list(code=stock$code,name=stock$name,ticker=stock$ticker,sector=stock$sector_name,available=TRUE,
    mode=mode,time=timestamp(now),stale=stale,prices=prices,latest=latest,
    finance=if(f$ok) as.list(f$value[1,,drop=FALSE]) else NULL,news=articles,
    text_mining=text_mining(if(n$ok) attr(n$value,"corpus") else NULL,stock,now,mode),
    scores=as.list(scores),signal=unname(label(scores["C"])),backtest=stats,
    bt_range=list(start=as.character(min(bt$entry)),end=as.character(max(bt$exit))),
    levels=list(s1=2*pivot-hi,pivot=pivot,r1=2*pivot-lo,high=hi,low=lo),
    audit=list(stock=null_audit(p),market=null_audit(m),sector=null_audit(if(sec$ok)sec$value else NULL),
      common=nrow(x),unmatched_stock=nrow(p)-nrow(x),unmatched_market=nrow(m)-nrow(x),sector_missing=sum(!is.finite(x$sector_adj)),
      sector_ok=sec$ok,finance_ok=f$ok,news_ok=n$ok,finance_missing=if(f$ok)sum(!is.finite(unlist(f$value[setdiff(names(f$value),"period")]))) else NA_integer_),
    issues=unname(Filter(Negate(is.null),list(if(!sec$ok) paste("업종 ETF:",sec$error),if(!f$ok) paste("재무:",f$error),if(!n$ok) paste("뉴스:",n$error),if(stale) "시세 지연: 모형 보류",market_note))))
}
collect_all <- function(w,mode,now) {
  lapply(seq_len(nrow(w)),function(i) {
    stock <- as.list(w[i,,drop=FALSE])
    message("[",stock$code,"] ",stock$name," / ",mode)
    b <- safe(collect_stock(stock,mode,now))
    if (!b$ok && mode=="live") {
      message("  온라인 조회 실패; 저장 자료 확인")
      live_error <- b$error
      b <- safe(collect_stock(stock,"snapshot",snapshot_time))
      if(b$ok) b$value$issues <- c(b$value$issues,paste("온라인 조회 실패:",live_error))
    }
    if (b$ok) return(b$value)
    list(code=stock$code,name=stock$name,ticker=stock$ticker,sector=stock$sector_name,available=FALSE,mode="unavailable",signal="보류",issues=list(paste("수집 불가:",b$error)))
  })
}
# 키를 로그, JSON, HTML에 넣지 않는다. 기존 환경변수 우선.
load_gemini_env <- function(project_root, original_wd=getwd()) {
  keys <- c("GEMINI_API_KEY","GEMINI_MODEL")
  explicit <- Sys.getenv(keys,unset="")
  paths <- unique(normalizePath(c(Sys.getenv("R_ENVIRON_USER",unset=""),file.path(path.expand("~"),".Renviron"),
    file.path(dirname(project_root),".Renviron"),file.path(project_root,".Renviron"),
    file.path(original_wd,".Renviron")),mustWork=FALSE))
  for(path in paths[nzchar(paths) & file.exists(paths) & !dir.exists(paths)]) {
    ok <- tryCatch(suppressWarnings(readRenviron(path)),error=function(e)FALSE)
    if(!isTRUE(ok)) message(".Renviron 읽기 실패: 파일 형식 확인")
  }
  for(i in seq_along(keys)) if(nzchar(trimws(explicit[i]))) do.call(Sys.setenv,setNames(list(explicit[i]),keys[i]))
  if(!nzchar(trimws(Sys.getenv("GEMINI_API_KEY")))) {
    google_key <- trimws(Sys.getenv("GOOGLE_API_KEY"))
    if(nzchar(google_key)) Sys.setenv(GEMINI_API_KEY=google_key)
  }
  invisible(nzchar(trimws(Sys.getenv("GEMINI_API_KEY"))))
}
write_explorer <- function(data,path="output/live/StockBrief_Explorer.html") {
  template <- paste(readLines("web/explorer.html",encoding="UTF-8",warn=FALSE),collapse="\n")
  js <- paste(readLines("web/explorer.js",encoding="UTF-8",warn=FALSE),collapse="\n")
  css <- paste(readLines("web/explorer.css",encoding="UTF-8",warn=FALSE),collapse="\n")
  data$stocks <- lapply(data$stocks,function(stock) {
    if(!is.null(stock$research)) stock$research <- lapply(stock$research,function(group) {
      group$items <- lapply(group$items,function(row) row[setdiff(names(row),"body_text")])
      group
    })
    stock
  })
  encoded <- as.character(jsonlite::toJSON(data,auto_unbox=TRUE,na="null",null="null",digits=12,dataframe="rows"))
  # script 요소를 종료시킬 수 있는 외부 기사 문자를 JSON 유니코드 이스케이프로 대체.
  encoded <- gsub("<",paste0(intToUtf8(92),"u003c"),encoded,fixed=TRUE)
  replace_once <- function(h,token,content) {
    t <- strsplit(h,token,fixed=TRUE)[[1]]
    stopifnot(length(t)==2)
    paste0(t[1],content,t[2])
  }
  html <- replace_once(template,"__EXPLORER_DATA__",encoded)
  html <- replace_once(html,"__EXPLORER_CSS__",css)
  html <- replace_once(html,"__EXPLORER_JS__",js)
  dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  writeLines(enc2utf8(html),path,useBytes=TRUE)
  normalizePath(path)
}
