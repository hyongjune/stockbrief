# 보도, 게시판 의견, 증권사 리서치를 독립 표본으로 수집한다.
naver_finance <- "https://finance.naver.com"
clean_evidence <- function(x) trimws(gsub("[[:space:]]+", " ", x))
evidence_row <- function(title, source, published, url, excerpt="", detail="제목") {
  list(title=clean_evidence(title), source=clean_evidence(source),
    published=published, url=url, excerpt=substr(clean_evidence(excerpt),1,300), detail=detail)
}
evidence_set <- function(rows, prefix, limit, status) {
  rows <- Filter(function(row) !is.na(row$title) && nzchar(row$title) &&
    !is.na(row$url) && grepl("^https?://",row$url), rows)
  keys <- vapply(rows,function(row) gsub("[[:punct:][:space:]]","",tolower(row$title)),"")
  urls <- vapply(rows,function(row) row$url,"")
  rows <- head(rows[!duplicated(keys) & !duplicated(urls)],limit)
  entries <- lapply(seq_along(rows),function(i) c(list(id=paste0(prefix,i)),rows[[i]]))
  list(status=if(length(entries)) paste0(status," · ",length(entries),"건") else paste0(status," · 항목 없음"),
    items=entries)
}
public_page <- function(url) {
  # 이 취합은 보조 데이터다. 접근 실패는 각 자료 유형에만 영향을 준다.
  req <- httr2::request(url) |> httr2::req_user_agent("Mozilla/5.0 (StockBrief personal course project)") |>
    httr2::req_timeout(12) |> httr2::req_retry(max_tries=3,backoff=function(i) 2*i)
  raw <- httr2::resp_body_raw(httr2::req_perform(req))
  xml2::read_html(raw,options=c("RECOVER","NOERROR","NOWARNING","NONET"))
}
node_label <- function(node, xpath) {
  value <- xml2::xml_text(xml2::xml_find_first(node,xpath))
  ifelse(is.na(value),"",clean_evidence(value))
}
naver_url <- function(node, base) {
  href <- xml2::xml_attr(node,"href")
  if(is.na(href) || !nzchar(href)) return("")
  url <- xml2::url_absolute(href,base)
  if(grepl("^https://finance[.]naver[.]com/",url)) url else ""
}
press_rows <- function(stock, time, original) {
  result <- safe(news_feed(stock,"live",time))
  corpus <- if(result$ok) attr(result$value,"corpus") else NULL
  strip_source <- function(title, source) {
    suffix <- paste0(" - ",source)
    ifelse(!is.na(source) & endsWith(title,suffix), substr(title,1L,nchar(title)-nchar(suffix)), title)
  }
  # 1) 본문을 읽을 수 있는 네이버 종목 뉴스 목록을 우선 사용
  readable <- safe(naver_news_rows(stock,time))
  rows <- if(readable$ok) readable$value else list()
  # 종목 뉴스 목록에 섞인 시장 일반 기사는 제목에 종목명(별칭)이 있을 때만 남긴다.
  alias <- stock_alias(stock)
  rows <- Filter(function(r) grepl(alias,r$title,ignore.case=TRUE),rows)
  label <- "네이버 증권 종목 뉴스(본문 링크)"
  if(!length(rows) && !is.null(corpus) && nrow(corpus)) {
    rows <- lapply(seq_len(nrow(corpus)),function(i) evidence_row(strip_source(corpus$title[i],corpus$source[i]),
      corpus$source[i],timestamp(corpus$published[i]),corpus$url[i]))
    label <- "Google 뉴스 제목(본문 링크 없음)"
  }
  if(!length(rows)) {
    if(is.data.frame(original)) original <- lapply(seq_len(nrow(original)),function(i) as.list(original[i,,drop=FALSE]))
    rows <- lapply(original,function(x) evidence_row(x$title,x$source,x$published,x$url))
    return(evidence_set(rows,"N",10,"기존에 저장된 기사 · 새 조회 실패"))
  }
  # 2) 같은 이슈 묶기: 제목 자카드 유사도. Google 7일 표본을 함께 넣어 반복 보도 건수를 센다.
  titles <- vapply(rows,function(r) r$title,"")
  pool <- titles
  if(!is.null(corpus) && nrow(corpus)) pool <- c(titles,strip_source(corpus$title,corpus$source))
  cl <- cluster_titles(pool)
  size <- tabulate(cl)
  for(i in seq_along(rows)) rows[[i]]$cluster_size <- size[cl[i]]
  rows <- rows[order(-size[cl[seq_along(rows)]],seq_along(rows))]
  keep <- !duplicated(cl[match(vapply(rows,function(r) r$title,""),titles)])
  rows <- rows[keep]
  evidence_set(rows,"N",8,paste0(label," · 이슈별 대표 1건 · 7일 표본 ",length(pool),"건 묶음"))
}
community_rows <- function(stock) {
  url <- paste0(naver_finance,"/item/board.naver?code=",stock$code)
  doc <- public_page(url)
  board <- xml2::xml_find_first(doc,"//table[td or tr or tbody][.//td[contains(concat(' ',normalize-space(@class),' '),' title ')]]")
  if(inherits(board,"xml_missing")) stop("게시판 목록을 읽을 수 없음")
  links <- head(xml2::xml_find_all(board,".//td[contains(concat(' ',normalize-space(@class),' '),' title ')]/a"),20)
  rows <- lapply(links,function(link) {
    row <- xml2::xml_parent(xml2::xml_parent(link))
    evidence_row(xml2::xml_text(link),"네이버 종목토론실",node_label(row,"./td[1]"),naver_url(link,url))
  })
  rows
}
report_rows <- function(stock, time) {
  url <- paste0(naver_finance,"/research/company_list.naver?searchType=itemCode&itemCode=",stock$code)
  doc <- public_page(url)
  table <- xml2::xml_find_first(doc,"//table[contains(concat(' ',normalize-space(@class),' '),' type_1 ')]")
  if(inherits(table,"xml_missing")) stop("리포트 목록을 읽을 수 없음")
  rows <- lapply(xml2::xml_find_all(table,".//tr[count(td)>=6]"),function(row) {
    code_link <- xml2::xml_attr(xml2::xml_find_first(row,"./td[1]/a"),"href")
    company <- node_label(row,"./td[1]")
    match_code <- !is.na(code_link) && grepl(paste0("code=",stock$code,"(&|$)"),code_link)
    if(!match_code && !identical(tolower(company),tolower(stock$name))) return(NULL)
    link <- xml2::xml_find_first(row,"./td[2]/a[contains(@href,'company_read')]")
    if(inherits(link,"xml_missing")) return(NULL)
    date <- node_label(row,"./td[5]")
    parsed_date <- suppressWarnings(as.Date(date,format=if(nchar(date)>8L) "%Y.%m.%d" else "%y.%m.%d"))
    if(is.na(parsed_date) || parsed_date > day_of(time) || parsed_date < day_of(time)-90L) return(NULL)
    evidence_row(xml2::xml_text(link),node_label(row,"./td[3]"),as.character(parsed_date),naver_url(link,url))
  })
  rows <- Filter(Negate(is.null),rows)
  firms <- vapply(rows,function(row) row$source,"")
  rows <- head(rows[!duplicated(firms)],5)
  rows
}
collect_evidence <- function(stocks, time=Sys.time()) {
  lapply(stocks,function(stock) {
    if(!isTRUE(stock$available)) return(stock)
    message("[관점 수집] ",stock$name)
    company <- company_source(stock$code,stock$name)
    query_name <- paste0('"',company$name,'"')
    stock$research <- list(
      press=press_rows(stock,time,stock$news),
      foreign=capture_evidence(function() rss_rows(query_name,time),"F",8,"최근 7일 영어권 뉴스 검색"),
      official=capture_evidence(function() {
        if(!nzchar(company$domain)) return(list())
        rows <- rss_rows(paste0("site:",company$domain," ",query_name),time,days=45L,source_limit=6L)
        lapply(rows,function(row) {row$detail <- "회사 도메인 검색 · 원문에서 발행자 확인";row})
      },"O",6,"최근 45일 회사 도메인 검색"),
      community=choose_source(list("네이버 공개 종목토론 목록"=function() public_community_rows(stock,time),
        "기존 네이버 토론 목록"=function() community_rows(stock)),"C",10),
      dc=capture_evidence(function() dc_rows(stock,time),"D",8,"디시 한국 주식 갤러리 최근 7일 제목 표본"),
      analyst=choose_source(list("네이버 공개 리서치 목록"=function() public_report_rows(stock,time),
        "기존 네이버 리포트 목록"=function() report_rows(stock,time),
        "리포트를 인용한 보도"=function() report_news_rows(stock,time),
        "저장된 리포트 인용 보도"=function() report_reference(stock,time)),"R",5))
    stock
  })
}

company_source <- function(code, name) {
  names_en <- c("005930"="Samsung Electronics","000660"="SK Hynix","005380"="Hyundai Motor",
    "035420"="Naver Corp","105560"="KB Financial Group","068270"="Celltrion")
  domains <- c("005930"="samsung.com","000660"="skhynix.com","005380"="hyundai.com",
    "035420"="navercorp.com","105560"="kbfg.com","068270"="celltrion.com")
  list(name=if(code %in% names(names_en)) unname(names_en[[code]]) else name,
    domain=if(code %in% names(domains)) unname(domains[[code]]) else "")
}
rss_rows <- function(query, time, english=TRUE, days=7L, source_limit=2L) {
  locale <- if(english) "&hl=en-US&gl=US&ceid=US:en" else "&hl=ko&gl=KR&ceid=KR:ko"
  url <- paste0("https://news.google.com/rss/search?q=",utils::URLencode(query,reserved=TRUE),locale)
  root <- xml2::read_xml(request_text(url),options=c("NONET","NOERROR","NOWARNING"))
  nodes <- xml2::xml_find_all(root,"//channel/item")
  field <- function(tag) xml2::xml_text(xml2::xml_find_first(nodes,tag))
  dates <- sub("^[A-Za-z]+, ","",field("pubDate"))
  for(i in 1:12) dates <- sub(month.abb[i],sprintf("%02d",i),dates,fixed=TRUE)
  ts <- as.POSIXct(dates,format="%d %m %Y %H:%M:%S GMT",tz="UTC")
  ix <- which(!is.na(ts) & ts<=time & ts>=time-days*86400)
  ix <- ix[order(ts[ix],decreasing=TRUE)]
  titles <- field("title")
  sources <- field("source")
  links <- field("link")
  ix <- ix[!is.na(sources[ix]) & nzchar(sources[ix])]
  if(length(ix)) ix <- ix[ave(seq_along(ix),sources[ix],FUN=seq_along)<=source_limit]
  lapply(ix,function(i) {
    suffix <- paste0(" - ",sources[i])
    title <- titles[i]
    if(!is.na(title) && endsWith(title,suffix)) title <- substr(title,1L,nchar(title)-nchar(suffix))
    evidence_row(title,sources[i],timestamp(ts[i]),links[i])
  })
}
dc_rows <- function(stock, time) {
  base <- "https://gall.dcinside.com/mgallery/board/lists/?id=krstock"
  url <- paste0(base,"&s_type=search_subject&s_keyword=",utils::URLencode(stock$name,reserved=TRUE))
  doc <- public_page(url)
  table <- xml2::xml_find_first(doc,"//table[contains(concat(' ',normalize-space(@class),' '),' gall_list ')]")
  if(inherits(table,"xml_missing")) stop("게시글 목록을 열 수 없음")
  matches <- xml2::xml_find_all(table,".//tr[td[@class='gall_num'] and td[contains(@class,'gall_tit')]]")
  pattern <- stock_alias(stock)
  rows <- lapply(head(matches,35),function(row) {
    a <- xml2::xml_find_first(row,"./td[contains(@class,'gall_tit')]/a[contains(@href,'/board/view')][1]")
    title <- xml2::xml_text(a)
    if(is.na(title) || !grepl(pattern,title,ignore.case=TRUE,fixed=FALSE) ||
       grepl("^([[]?(단독|속보|기사|뉴스))",title)) return(NULL)
    board_date <- xml2::xml_attr(xml2::xml_find_first(row,"./td[contains(@class,'gall_date')]"),"title")
    parsed <- suppressWarnings(as.Date(substr(board_date,1,10),format="%Y-%m-%d"))
    if(is.na(parsed) || parsed<day_of(time)-7L || parsed>day_of(time)) return(NULL)
    href <- xml2::xml_attr(a,"href")
    if(is.na(href)) return(NULL)
    link <- xml2::url_absolute(href,base)
    if(!grepl("^https://gall[.]dcinside[.]com/",link)) return(NULL)
    evidence_row(title,"디시 한국 주식 갤러리",board_date,link)
  })
  head(Filter(Negate(is.null),rows),8)
}
capture_evidence <- function(fetch, prefix, limit, label) {
  result <- safe(fetch())
  group <- evidence_set(result$value,prefix,limit,if(result$ok) label else paste(label,"· 조회 실패"))
  if(!result$ok) group$detail <- result$error
  group
}
# 거시 지표: FRED 공개 CSV를 먼저 쓰고, 실패하면 Yahoo Finance 같은 지표(KRW=X, ^TNX)로 대체한다.
# 어느 출처의 값인지와 실패 원인을 함께 남긴다.
macro_indicators <- function(time) {
  specs <- list(
    list(key="DEXKOUS",label="원·달러 환율",unit="원",yahoo="KRW=X",yahoo_label="Yahoo Finance KRW=X"),
    list(key="DGS10",label="미국 10년 국채 금리",unit="%",yahoo="^TNX",yahoo_label="Yahoo Finance ^TNX"))
  lapply(specs,function(sp) {
    intro <- list(label=sp$label,unit=sp$unit,url=paste0("https://fred.stlouisfed.org/series/",sp$key))
    fred <- safe({
      feed <- paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=",sp$key,
        "&cosd=",format(day_of(time)-50L),"&coed=",format(day_of(time)))
      req <- httr2::request(feed) |> httr2::req_user_agent("Mozilla/5.0 (StockBrief personal course project)") |>
        httr2::req_timeout(30) |> httr2::req_retry(max_tries=3,backoff=function(i) 3*i)
      txt <- httr2::resp_body_string(httr2::req_perform(req),encoding="UTF-8")
      if(!grepl(sp$key,substr(txt,1,200),fixed=TRUE)) stop("CSV가 아닌 응답")
      table <- read.csv(text=txt,check.names=FALSE,na.strings=c(".",""))
      dates <- as.Date(table[[1]],format="%Y-%m-%d")
      values <- suppressWarnings(as.numeric(table[[sp$key]]))
      ix <- which(is.finite(values) & !is.na(dates) & dates<=day_of(time))
      if(!length(ix)) stop("관측값 없음")
      last <- tail(ix[order(dates[ix])],1)
      list(value=values[last],date=as.character(dates[last]),source="FRED")
    })
    if(fred$ok) return(c(intro,fred$value))
    message("FRED ",sp$key," 실패: ",fred$error," → Yahoo 대체")
    yahoo <- safe({
      url <- paste0("https://query1.finance.yahoo.com/v8/finance/chart/",utils::URLencode(sp$yahoo,reserved=TRUE),"?range=1mo&interval=1d")
      obj <- json(request_text(url))$chart$result[[1]]
      close <- vapply(obj$indicators$quote[[1]]$close,function(v) if(is.null(v)) NA_real_ else as.numeric(v),numeric(1))
      dates <- as.Date(format(as.POSIXct(unlist(obj$timestamp),origin="1970-01-01",tz="UTC"),tz=kst,format="%Y-%m-%d"))
      ix <- which(is.finite(close) & dates<day_of(time))
      if(!length(ix)) stop("관측값 없음")
      last <- tail(ix,1)
      list(value=close[last],date=as.character(dates[last]),source=sp$yahoo_label,
        url=paste0("https://finance.yahoo.com/quote/",utils::URLencode(sp$yahoo,reserved=TRUE)),
        note=paste("FRED 조회 실패:",substr(fred$error,1,80)))
    })
    if(yahoo$ok) return(utils::modifyList(intro,yahoo$value))
    c(intro,list(status=paste("조회 실패 · FRED:",substr(fred$error,1,60),"/ Yahoo:",substr(yahoo$error,1,60))))
  })
}

naver_public_json <- function(path, query) {
  req <- httr2::request(paste0("https://stock.naver.com",path)) |>
    httr2::req_timeout(8) |> httr2::req_headers(Accept="application/json")
  if(length(query)) req <- do.call(httr2::req_url_query,c(list(req),query))
  res <- httr2::resp_body_json(httr2::req_perform(req),simplifyVector=FALSE)
  if(is.list(res$result)) res$result else if(is.list(res$data)) res$data else res
}
field_text <- function(row, keys) {
  for(key in keys) {
    value <- row[[key]]
    if((is.character(value)||is.numeric(value)) && length(value)==1L && !is.na(value) && nzchar(trimws(as.character(value)))) return(as.character(value))
  }
  ""
}
public_community_rows <- function(stock,time) {
  body <- naver_public_json("/api/community/discussion/posts/by-item",list(itemCode=stock$code,
    discussionType="domesticStock",pageSize="18",isHolderOnly="false",excludesItemNews="true",isItemNewsOnly="false"))
  posts <- body$posts
  if(is.null(posts)) posts <- body$items
  if(is.list(posts) && !is.null(posts$contents)) posts <- posts$contents
  if(!is.list(posts)) stop("종목토론 응답에 게시글 목록 없음")
  rows <- lapply(posts,function(post) {
    if(!is.list(post)) return(NULL)
    id <- field_text(post,c("postId","id","nid","discussionPostId"))
    title <- field_text(post,c("title","postTitle","subject"))
    time_label <- field_text(post,c("writtenAt","createdAt","createdDate","publishedAt","writeDate","registerDateTime"))
    code <- field_text(post,c("itemCode","stockCode"))
    if(nzchar(code) && code!=stock$code) return(NULL)
    date <- suppressWarnings(as.Date(substr(time_label,1,10),format="%Y-%m-%d"))
    if(!grepl("^[0-9]+$",id) || !nzchar(title) || is.na(date) || date<day_of(time)-7L || date>day_of(time)) return(NULL)
    evidence_row(title,"네이버 종목토론실",time_label,
      paste0("https://m.stock.naver.com/domestic/stock/",stock$code,"/discussion/",id))
  })
  Filter(Negate(is.null),rows)
}
public_report_rows <- function(stock,time) {
  body <- naver_public_json("/api/stockSecurity/researches/v2/company",list(itemCodes=stock$code,index="0",size="16"))
  if(!is.list(body$items)) stop("리서치 응답에 목록 없음")
  rows <- lapply(body$items,function(row) {
    if(!is.list(row)) return(NULL)
    source <- field_text(row,c("brokerName","securitiesName","writer","providerName","researchProvider"))
    if(!nzchar(source) && is.list(row$broker)) source <- field_text(row$broker,c("name","brokerName"))
    title <- field_text(row,c("title","researchTitle","subject"))
    code <- field_text(row,c("itemCode","stockCode"))
    stamp <- field_text(row,c("writeDate","writtenAt","createdAt","publishedAt","registeredAt","reportDate","publishDate","date","registrationDate"))
    date <- suppressWarnings(as.Date(substr(stamp,1,10),format="%Y-%m-%d"))
    if(is.na(date)) date <- suppressWarnings(as.Date(substr(stamp,1,10),format="%Y.%m.%d"))
    if(is.na(date)) date <- suppressWarnings(as.Date(substr(stamp,1,8),format="%Y%m%d"))
    if(nzchar(code) && code!=stock$code) return(NULL)
    if(!nzchar(title)||!nzchar(source)||is.na(date)||date<day_of(time)-90L||date>day_of(time)) return(NULL)
    url <- field_text(row,c("pdfUrl","attachFileUrl","fileUrl"))
    if(!grepl("^https://",url)) {
      id <- field_text(row,c("nid","id","researchId"))
      if(!grepl("^[0-9]+$",id)) return(NULL)
      url <- paste0(naver_finance,"/research/company_read.naver?nid=",id)
    }
    evidence_row(title,source,as.character(date),url,detail="네이버 공개 리서치 목록")
  })
  rows <- Filter(Negate(is.null),rows)
  firms <- vapply(rows,function(row) row$source,"")
  rows[!duplicated(firms)]
}
report_news_rows <- function(stock,time) {
  name <- if(stock$code=="035420") "NAVER" else stock$name
  rows <- rss_rows(paste0('"',name,'" "리포트 브리핑" site:newspim.com'),time,
    english=FALSE,days=60L,source_limit=12L)
  rows <- Filter(function(row) grepl("리포트 브리핑",row$title,fixed=TRUE)&&grepl(name,row$title,fixed=TRUE),rows)
  lapply(rows,function(row) {
    broker <- sub("^.* - ","",row$title)
    if(broker!=row$title && grepl("증권|투자",broker)) row$source <- paste0(broker," · 뉴스핌")
    row$detail <- "언론의 증권사 리포트 인용 기사"
    row
  })
}
report_reference <- function(stock,time) {
  path <- "data/report_reference.csv"
  if(!file.exists(path)) return(list())
  table <- read.csv(path,colClasses="character",fileEncoding="UTF-8")
  date <- as.Date(table$published,format="%Y-%m-%d")
  ix <- which(table$code==stock$code & !is.na(date) & date<=day_of(time) & date>=day_of(time)-90L)
  lapply(ix,function(i) evidence_row(table$title[i],table$source[i],table$published[i],table$url[i],
    detail="저장된 언론 인용 기사"))
}
choose_source <- function(fetches,prefix,limit) {
  notes <- character()
  for(label in names(fetches)) {
    result <- safe(fetches[[label]]())
    if(result$ok) {
      group <- evidence_set(result$value,prefix,limit,label)
      if(length(group$items)) {
        group$detail <- paste(notes,collapse=" / ")
        return(group)
      }
      notes <- c(notes,paste0(label,": 조건에 맞는 항목 없음"))
    } else {
      notes <- c(notes,paste0(label,": ",result$error))
    }
  }
  list(status="확보한 항목 없음",items=list(),detail=paste(notes,collapse=" / "))
}

# 네이버 증권 모바일 종목 뉴스 API. 응답 구조가 바뀌어도 officeId/articleId 쌍을 찾아 쓴다.
naver_news_rows <- function(stock,time) {
  url <- paste0("https://m.stock.naver.com/api/news/stock/",stock$code,"?pageSize=40&page=1")
  req <- httr2::request(url) |> httr2::req_user_agent("Mozilla/5.0 StockBrief course project") |>
    httr2::req_timeout(10) |> httr2::req_headers(Accept="application/json",Referer=paste0("https://m.stock.naver.com/domestic/stock/",stock$code,"/news"))
  body <- httr2::resp_body_json(httr2::req_perform(req),simplifyVector=FALSE)
  found <- list()
  walk <- function(node) {
    if(!is.list(node)) return(invisible())
    if(!is.null(node$officeId) && !is.null(node$articleId) && !is.null(node$title)) {
      found[[length(found)+1L]] <<- node
      return(invisible())
    }
    for(x in node) walk(x)
  }
  walk(body)
  if(!length(found)) stop("뉴스 응답에 기사 목록 없음")
  rows <- lapply(found,function(a) {
    stamp <- field_text(a,c("datetime","dateTime","publishedAt"))
    ts <- as.POSIXct(substr(gsub("[^0-9]","",stamp),1,12),format="%Y%m%d%H%M",tz=kst)
    if(is.na(ts) || ts>time || ts<time-7*86400) return(NULL)
    title <- body_plain(field_text(a,c("title","titleFull")))
    office <- field_text(a,c("officeName","officeHname","pressName"))
    evidence_row(title,office,timestamp(ts),paste0("https://n.news.naver.com/mnews/article/",a$officeId,"/",a$articleId),
      detail="네이버 증권 종목 뉴스")
  })
  Filter(Negate(is.null),rows)
}

stock_alias <- function(stock) {
  aliases <- c("005930"="삼성전자|삼전|삼성","000660"="SK하이닉스|하이닉스|하닉",
    "005380"="현대차|현대자동차|현차","035420"="NAVER|네이버","105560"="KB금융|국민은행","068270"="셀트리온")
  if(stock$code %in% names(aliases)) aliases[[stock$code]] else stock$name
}
