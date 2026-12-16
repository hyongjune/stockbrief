# 한국어 제목용 교육용 사전. Bing 이진·AFINN 가중치 방법을 응용하되
# 영어 원본 사전을 한국어에 그대로 적용하지 않는다.
lex <- data.frame(term=c("급등","상승","반등","호조","개선","수주","흑자전환","상향","증가","신고가",
 "급락","하락","부진","악화","적자전환","하향","손실","감소","리콜","쇼크"),
 weight=c(3,1,2,2,1,1,3,2,1,2,-3,-1,-2,-2,-3,-2,-2,-1,-2,-3))
score_text <- function(titles) {
 hits <- lapply(titles,function(t) lex[vapply(lex$term,function(k)grepl(k,t,fixed=TRUE),logical(1)),,drop=FALSE])
 binary <- vapply(hits,function(h) sum(sign(h$weight)),numeric(1))
 weighted <- vapply(hits,function(h) sum(h$weight),numeric(1))
 covered <- vapply(hits,nrow,integer(1))>0
 list(n=length(titles),matched=sum(covered),positive=sum(binary>0),negative=sum(binary<0),
 neutral=sum(binary==0 & covered),unmatched=sum(!covered),
 binary_mean=if(any(covered))mean(binary[covered]) else NA_real_,
 weighted_mean=if(any(covered))mean(weighted[covered]) else NA_real_)
}
clean_titles <- function(x) {
 x <- trimws(as.character(x)); x <- x[!is.na(x)&nzchar(x)]
 x[!duplicated(gsub("[[:punct:][:space:]]","",x))]
}
topic_summary <- function(titles) {
 if(length(titles)<50) return(list(status="보류: 제목 50건 미만",n=length(titles),items=list()))
 if(!requireNamespace("stm",quietly=TRUE))return(list(status="보류: 선택 패키지 stm 미설치",n=length(titles),items=list()))
 tryCatch({
   p <- stm::textProcessor(titles,language="other",stem=FALSE,removestopwords=FALSE,
        removenumbers=TRUE,removepunctuation=TRUE,wordLengths=c(2,Inf),verbose=FALSE)
   d <- stm::prepDocuments(p$documents,p$vocab,lower.thresh=2,verbose=FALSE)
   if(length(d$documents)<40 || length(d$vocab)<20) stop("전처리 후 문서/어휘 부족")
   fit <- stm::stm(d$documents,d$vocab,K=3,seed=2026,max.em.its=75,verbose=FALSE)
   terms <- stm::labelTopics(fit,n=5)$prob
   list(status="실행: 탐색용 STM K=3",n=length(d$documents),
        items=lapply(seq_len(nrow(terms)),function(i)list(terms=paste(terms[i,],collapse=" · "),share=mean(fit$theta[,i]))))
 },error=function(e)list(status=paste("보류:",conditionMessage(e)),n=length(titles),items=list()))
}
text_mining <- function(corpus,stock,now,mode) {
 titles <- if(is.null(corpus)) character() else clean_titles(corpus$title)
 # 선택 입력: 사용자가 합법적으로 수집한 익명 공개 게시글 제목 CSV.
 # 직접 사이트에 자동 요청하지 않음. 종목 코드, 게시 시각, 제목만 입력.
 community <- character()
 path <- "data/community_titles.csv"
 if(file.exists(path)) community <- tryCatch({
   c <- read.csv(path,colClasses="character",fileEncoding="UTF-8")
   stopifnot(all(c("code","published","title") %in% names(c)))
   t <- as.POSIXct(c$published,format="%Y-%m-%d %H:%M:%S",tz=kst)
   clean_titles(c$title[which(c$code==stock$code & !is.na(t) & t<=now & t>=now-7*86400)])
 },error=function(e) character())
 list(news=score_text(titles),community=score_text(community),topics=topic_summary(titles),
      method="한국어 금융어휘 이진·가중치 비교 (Bing/AFINN 방식 응용)",window="최근 7일 RSS 검색 표본; 커뮤니티는 선택 CSV")
}
