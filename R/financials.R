# 연결 재무제표(손익·재무상태·현금흐름)를 읽고 검증한 뒤 파생 지표를 계산한다.
statement_data <- function(code) {
  path <- file.path("data/financials", paste0(code, "_statements.csv"))
  if (!file.exists(path)) return(NULL)
  f <- read.csv(path, colClasses = "character", fileEncoding = "UTF-8")
  need <- c("statement", "statement_name", "account", "previous_label", "previous", "current_label", "current", "unit")
  if (!all(need %in% names(f))) stop("재무제표 CSV 열 누락: ", paste(setdiff(need, names(f)), collapse = ", "))
  f$previous <- number(f$previous)
  f$current <- number(f$current)
  bad <- !is.finite(f$previous) | !is.finite(f$current)
  if (any(bad)) stop("재무제표 숫자 변환 실패: ", paste(f$account[bad], collapse = ", "))
  if (anyDuplicated(paste(f$statement, f$account))) stop("재무제표 계정 중복")
  v <- function(st, acc, col = "current") {
    x <- f[[col]][f$statement == st & f$account == acc]
    if (length(x) == 1L) x else NA_real_
  }
  # 검증 1: 자산총계 = 부채총계 + 자본총계 (두 시점 모두)
  for (col in c("previous", "current")) {
    gap <- v("balance", "자산총계", col) - v("balance", "부채총계", col) - v("balance", "자본총계", col)
    if (!is.finite(gap) || abs(gap) > 1) stop("재무상태표 항등식 불일치 (", col, "): ", gap)
  }
  # 검증 2: 매출액 - 매출원가 = 매출총이익, 매출총이익 - 판관비 = 영업이익
  for (col in c("previous", "current")) {
    g1 <- v("quarter", "매출액", col) - v("quarter", "매출원가", col) - v("quarter", "매출총이익", col)
    g2 <- v("quarter", "매출총이익", col) - v("quarter", "판매비와관리비", col) - v("quarter", "영업이익", col)
    if (!is.finite(g1) || !is.finite(g2) || abs(g1) > 1 || abs(g2) > 1) stop("손익계산서 합계 불일치 (", col, ")")
  }
  ratio <- function(a, b) ifelse(is.finite(a) & is.finite(b) & b != 0, 100 * a / b, NA_real_)
  growth <- function(st, acc) ratio(v(st, acc) - v(st, acc, "previous"), v(st, acc, "previous"))
  fcf <- function(col) v("cash", "영업활동현금흐름", col) - v("cash", "유형자산 취득 지출", col) - v("cash", "무형자산 취득 지출", col)
  netcash <- function(col) v("balance", "현금및현금성자산", col) + v("balance", "단기금융상품", col) -
    v("balance", "단기차입금", col) - v("balance", "장기차입금", col)
  label <- function(st, col) unique(f[[paste0(col, "_label")]][f$statement == st])[1]
  derived <- data.frame(
    metric = c("분기 매출 증가율", "분기 영업이익 증가율", "분기 영업이익률", "분기 순이익률",
               "부채비율", "유동비율", "순현금(현금+단기금융-차입금)", "잉여현금흐름(영업CF-설비·무형 투자)", "주주환원(배당+자사주)"),
    previous = c(NA, NA, ratio(v("quarter", "영업이익", "previous"), v("quarter", "매출액", "previous")),
                 ratio(v("quarter", "당기순이익", "previous"), v("quarter", "매출액", "previous")),
                 ratio(v("balance", "부채총계", "previous"), v("balance", "자본총계", "previous")),
                 ratio(v("balance", "유동자산", "previous"), v("balance", "유동부채", "previous")),
                 netcash("previous"), fcf("previous"),
                 v("cash", "배당금 지급", "previous") + v("cash", "자기주식 취득", "previous")),
    current = c(growth("quarter", "매출액"), growth("quarter", "영업이익"),
                ratio(v("quarter", "영업이익"), v("quarter", "매출액")),
                ratio(v("quarter", "당기순이익"), v("quarter", "매출액")),
                ratio(v("balance", "부채총계"), v("balance", "자본총계")),
                ratio(v("balance", "유동자산"), v("balance", "유동부채")),
                netcash("current"), fcf("current"),
                v("cash", "배당금 지급") + v("cash", "자기주식 취득")),
    unit = c("%", "%", "%", "%", "%", "%", "백만원", "백만원", "백만원"),
    basis = c(rep("quarter", 4), rep("balance", 3), rep("cash", 2)),
    stringsAsFactors = FALSE)
  src_path <- "data/financials/sources.csv"
  src <- if (file.exists(src_path)) read.csv(src_path, colClasses = "character", fileEncoding = "UTF-8") else NULL
  src <- if (!is.null(src)) src[src$code == code, , drop = FALSE] else NULL
  list(basis = if ("basis" %in% names(f)) f$basis[1] else "연결",
       unit = f$unit[1],
       periods = lapply(setNames(unique(f$statement), unique(f$statement)), function(st)
         list(name = f$statement_name[f$statement == st][1], previous = label(st, "previous"), current = label(st, "current"))),
       rows = f[c("statement", "account", "previous", "current")],
       derived = derived,
       source = if (!is.null(src) && nrow(src)) list(label = src$label[1], url = src$url[1]) else NULL,
       checks = c("자산총계 = 부채총계 + 자본총계 (두 시점)", "매출액 − 매출원가 = 매출총이익", "매출총이익 − 판관비 = 영업이익"))
}
