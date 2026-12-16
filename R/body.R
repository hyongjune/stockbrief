# Open source bodies only. Provider content is untrusted input, never script.
body_plain <- function(value) {
  if(!length(value)) return("")
  value <- paste(value,collapse="\n")
  if(grepl("<[a-zA-Z][^>]*>",value)) {
    doc <- xml2::read_html(charToRaw(enc2utf8(value)),encoding="UTF-8",options=c("RECOVER","NONET"))
    xml2::xml_remove(xml2::xml_find_all(doc,"//script|//style|//iframe|//noscript"))
    value <- xml2::xml_text(xml2::xml_find_first(doc,"//body"))
  }
  if(is.na(value)) return("")
  value <- gsub("[[:alnum:]._%+-]+@[[:alnum:].-]+[.][[:alpha:]]{2,}","[이메일 생략]",value)
  value <- gsub("01[016789][ -]?[0-9]{3,4}[ -]?[0-9]{4}","[연락처 생략]",value)
  trimws(gsub("[\r\t ]+"," ",value))
}
body_text_fields <- function(node) {
  if(is.character(node)) return(body_plain(node))
  if(!is.list(node)) return("")
  texts <- unlist(lapply(node[intersect(names(node),c("text","body","content","html","value","children","paragraphs"))],
    body_text_fields),use.names=FALSE)
  if(!length(texts) && is.null(names(node))) {
    texts <- unlist(lapply(node,body_text_fields),use.names=FALSE)
  }
  paste(texts[nzchar(texts)],collapse="\n")
}
body_candidate <- function(node, fields, depth=0L) {
  if(!is.list(node)||depth>5L) return("")
  direct <- lapply(node[intersect(fields,names(node))],body_text_fields)
  found <- unlist(Filter(nzchar,direct),use.names=FALSE)
  if(length(found)) return(found[which.max(nchar(found))])
  found <- vapply(node,function(x) body_candidate(x,fields,depth+1L),"")
  if(length(found)) return(found[which.max(nchar(found))])
  ""
}
same_as_title <- function(body,title) {
  norm <- function(x) gsub("[[:space:][:punct:]]","",tolower(x))
  identical(norm(body),norm(title))
}
body_file_links <- function(node, depth=0L) {
  if(depth>6L) return(character())
  if(is.character(node)) return(node[grepl("^https://",node)&grepl("\\.pdf([?#/]|$)|maildownload|research.*download",node,ignore.case=TRUE)])
  if(!is.list(node)) return(character())
  unique(unlist(lapply(node,body_file_links,depth=depth+1L),use.names=FALSE))
}
public_pdf_host <- function(url) {
  grepl(paste0("^https://([a-z0-9-]+[.])*(",
    paste(c("naver[.]com","pstatic[.]net","myasset[.]com","miraeasset[.]com","alphasquare[.]co[.]kr",
      "imfnsec[.]com","kbsec[.]com","hanaw[.]com","eugenefn[.]com","ks[.]co[.]kr","sks[.]co[.]kr",
      "kiwoom[.]com","fnguide[.]com","daishin[.]com","shinhansec[.]com","eugenefn[.]com",
      "ds-sec[.]co[.]kr","hanwhawm[.]com","yuantakorea[.]com","samsungpop[.]com","truefriend[.]com",
      "nhqv[.]com","hmsec[.]com","ibks[.]com","nate[.]com"),collapse="|"),")/"),url,ignore.case=TRUE)
}
# 증권사 PDF는 2단 편집(본문 + 주가·지분 사이드바)이 많다. pdf_text의 줄 안에서 3칸 이상 공백으로
# 나뉜 조각을 시작 위치로 왼쪽/오른쪽 단에 배정하고, 한글이 더 많은 단만 본문으로 남긴다.
main_column <- function(page) {
  lines <- strsplit(page,"\n",fixed=TRUE)[[1]]
  width <- max(c(1,nchar(lines)))
  segs <- do.call(rbind,lapply(seq_along(lines),function(i) {
    m <- gregexpr("\\S+(?: {1,2}\\S+)*",lines[i],perl=TRUE)[[1]]
    if(m[1]<0) return(NULL)
    data.frame(line=i,start=as.integer(m),text=regmatches(lines[i],list(m))[[1]],stringsAsFactors=FALSE)
  }))
  if(is.null(segs)||!nrow(segs)) return(page)
  segs$side <- ifelse(segs$start < width*0.33,"L","R")
  hangul <- tapply(nchar(gsub("[^가-힣]","",segs$text)),segs$side,sum)
  if(length(hangul)<2) return(paste(segs$text,collapse=" "))
  main <- names(which.max(hangul))
  # 한쪽 단이 한글의 80% 이상을 차지할 때만 다른 단을 버린다(1단 편집은 그대로).
  if(max(hangul)/sum(hangul) < 0.8) return(paste(tapply(segs$text,segs$line,paste,collapse=" "),collapse="\n"))
  keep <- segs[segs$side==main,]
  paste(tapply(keep$text,keep$line,paste,collapse=" "),collapse="\n")
}
read_report_pdf <- function(url) {
  if(!public_pdf_host(url)) stop("허용된 공개 리서치 PDF 주소를 확인하지 못함")
  url <- sub("#.*$","",url)
  req <- httr2::request(url) |> httr2::req_timeout(16) |>
    httr2::req_options(maxfilesize=20*1024^2,followlocation=0L)
  response <- httr2::req_perform(req)
  if(httr2::resp_status(response)>=300L) stop("PDF가 다른 주소로 이동됨")
  raw <- httr2::resp_body_raw(response)
  if(length(raw)<5L || !identical(raw[1:5],charToRaw("%PDF-"))) stop("PDF 응답이 아님")
  pages <- suppressMessages(pdftools::pdf_text(raw))
  cleaned <- vapply(pages,function(pg) body_plain(main_column(pg)),"")
  if(!any(nchar(cleaned)>=30L)) stop("PDF 텍스트 추출 실패: 이미지 PDF 또는 접근 불가")
  text <- paste(paste0("[PDF ",seq_along(cleaned),"쪽]\n",cleaned),collapse="\n\n")
  list(text=text,kind="PDF 원문 텍스트",pages=length(pages),text_pages=sum(nzchar(cleaned)),url=url)
}
read_discussion_body <- function(row, category) {
  if(category=="community") {
    id <- sub("^.*/([0-9]+)([?#].*)?$","\\1",row$url)
    if(!grepl("^[0-9]+$",id)) id <- sub("^.*[?&]nid=([0-9]+).*$","\\1",row$url)
    if(grepl("^[0-9]+$",id)) {
      found <- safe(naver_public_json(paste0("/api/community/discussion/posts/",id),list()))
      if(found$ok) {
        node <- if(is.list(found$value$post)) found$value$post else found$value
        body <- body_candidate(node,c("postContent","postBody","body","content","contents","contentHtml","contentText","description"))
        if(nzchar(body)&&!same_as_title(body,row$title)) return(list(text=body,kind="게시글 본문"))
      }
    }
  }
  expected <- if(category=="community") "^https://(m[.]stock[.]naver[.]com|stock[.]naver[.]com|finance[.]naver[.]com)/" else
    "^https://gall[.]dcinside[.]com/"
  if(!grepl(expected,row$url)) stop("게시글 공개 주소를 확인하지 못함")
  doc <- public_page(row$url)
  xpath <- if(category=="community") "//*[@id='body']|//article//*[contains(@class,'post_content') or contains(@class,'PostContent')]" else
    "//div[contains(concat(' ',normalize-space(@class),' '),' write_div ')]"
  nodes <- xml2::xml_find_all(doc,xpath)
  if(length(nodes)) xml2::xml_remove(xml2::xml_find_all(nodes,".//script|.//style|.//img|.//iframe"))
  body <- body_plain(xml2::xml_text(nodes))
  if(!nzchar(body)||same_as_title(body,row$title)) stop("제목 외 공개 본문을 읽지 못함")
  list(text=body,kind="게시글 본문")
}
read_analyst_body <- function(row, code) {
  candidates <- character()
  lookup <- "data/report_originals.csv"
  if(file.exists(lookup)) {
    known <- read.csv(lookup,colClasses="character",fileEncoding="UTF-8")
    candidates <- known$url[known$code==code & known$title==row$title]
  }
  if(public_pdf_host(row$url)) candidates <- unique(c(candidates,row$url))
  id <- sub("^.*[?&]nid=([0-9]+).*$","\\1",row$url)
  if(grepl("^[0-9]+$",id)) {
    path <- paste0("/api/stockSecurity/researches/v2/company/",id,"/detail-page")
    found <- safe(naver_public_json(path,list(itemCode=code,size="1")))
    if(found$ok) {
      node <- found$value$researchContent
      if(is.null(node)) node <- found$value
      candidates <- unique(c(body_file_links(node),candidates))
      txt <- body_candidate(node,c("researchContent","reportContent","content","body","contentHtml"))
      if(nchar(txt)>=120L&&!same_as_title(txt,row$title)) web_body <- txt
    }
    doc <- safe(public_page(row$url))
    if(doc$ok) {
      href <- xml2::xml_attr(xml2::xml_find_all(doc$value,"//a[@href]"),"href")
      links <- href[!is.na(href)&grepl("\\.pdf([?#]|$)|maildownload",href,ignore.case=TRUE)]
      if(length(links)) candidates <- unique(c(candidates,xml2::url_absolute(links,row$url)))
      if(!exists("web_body",inherits=FALSE)) {
        txt <- body_plain(node_label(doc$value,"(//td[contains(@class,'view_cnt')]|//div[contains(@class,'view_content')])[1]"))
        if(nchar(txt)>=120L&&!same_as_title(txt,row$title)) web_body <- txt
      }
    }
  }
  candidates <- candidates[vapply(candidates,public_pdf_host,logical(1))]
  failures <- character()
  for(link in candidates) {
    result <- safe(read_report_pdf(link))
    if(result$ok) return(result$value)
    failures <- c(failures,result$error)
  }
  if(exists("web_body",inherits=FALSE)) return(list(text=web_body,kind="공개 웹 본문 · PDF 미확인"))
  if(length(failures)) stop(failures[[1]],call.=FALSE)
  stop("접근 가능한 증권사 PDF 또는 공개 웹 본문 없음")
}
read_article_body <- function(row) {
  if(grepl("^https://news[.]google[.]com/",row$url)) stop("Google 뉴스 중계 링크라 본문 주소 미확인")
  if(!grepl("^https://",row$url)) stop("기사 주소 형식 오류")
  doc <- public_page(row$url)
  xpath <- "//*[@id='dic_area']|//*[@id='articleBodyContents']|//article|//*[@itemprop='articleBody']"
  nodes <- xml2::xml_find_all(doc,xpath)
  if(!length(nodes)) stop("기사 본문 영역을 찾지 못함")
  xml2::xml_remove(xml2::xml_find_all(nodes,".//script|.//style|.//figure|.//table|.//em[contains(@class,'img_desc')]"))
  body <- body_plain(xml2::xml_text(nodes[[1]]))
  if(nchar(body)<150L || same_as_title(body,row$title)) stop("제목 외 기사 본문이 짧음")
  list(text=body,kind="기사 본문")
}
collect_bodies <- function(stocks, discussion_reader=read_discussion_body, analyst_reader=read_analyst_body, article_reader=read_article_body) {
  lapply(stocks,function(stock) {
    if(!isTRUE(stock$available)) return(stock)
    message("[본문 수집] ",stock$name)
    for(category in intersect(c("press","analyst","community","dc"),names(stock$research))) {
      group <- stock$research[[category]]
      group$items <- lapply(group$items,function(row) {
        row$excerpt <- NULL
        row$pages <- row$text_pages <- row$original_url <- NULL
        result <- safe(if(category=="analyst") analyst_reader(row,stock$code) else if(category=="press") article_reader(row) else discussion_reader(row,category))
        row$body_text <- if(result$ok) result$value$text else NULL
        row$body_ok <- result$ok && is.character(row$body_text) && length(row$body_text)==1L && nzchar(row$body_text)
        row$body_kind <- if(row$body_ok) result$value$kind else "본문 확보 실패"
        row$body_error <- if(!row$body_ok) result$error else NULL
        if(row$body_ok && length(result$value$pages)) {
          row$pages <- result$value$pages
          row$text_pages <- result$value$text_pages
          row$original_url <- result$value$url
        }
        row
      })
      group$body_count <- sum(vapply(group$items,function(row) isTRUE(row$body_ok),logical(1)))
      group$status <- paste0("본문 ",group$body_count,"건 / 수집 목록 ",length(group$items),"건")
      stock$research[[category]] <- group
    }
    stock
  })
}
