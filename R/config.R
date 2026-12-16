# 설정 파일과 환경변수를 합친다. 키와 전화번호는 환경변수에서만 읽는다.
read_config <- function(path = "config/brief.dcf") {
  defaults <- list(stock = "005930", send_time = "08:00", weekdays_only = "yes",
                   report_url = "")
  cfg <- defaults
  if (file.exists(path)) {
    lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
    lines <- lines[!grepl("^\\s*(#|$)", lines)]
    for (line in lines) {
      key <- trimws(sub(":.*$", "", line))
      value <- trimws(sub("^[^:]*:", "", line))
      if (nzchar(key)) cfg[[key]] <- value
    }
  }
  env <- c(stock = "BRIEF_STOCK", send_time = "BRIEF_SEND_TIME", report_url = "BRIEF_REPORT_URL")
  for (k in names(env)) {
    v <- trimws(Sys.getenv(env[[k]]))
    if (nzchar(v)) cfg[[k]] <- v
  }
  if (!grepl("^([01][0-9]|2[0-3]):[0-5][0-9]$", cfg$send_time)) stop("send_time은 HH:MM 형식이어야 합니다: ", cfg$send_time)
  if (!grepl("^[0-9]{6}$", cfg$stock)) stop("stock은 6자리 종목코드여야 합니다: ", cfg$stock)
  cfg$weekdays_only <- tolower(cfg$weekdays_only) %in% c("yes", "true", "1")
  cfg
}
# 실행 시 종목 하나를 고른다: 명령행 > 환경변수/설정 > RStudio 메뉴
choose_stock <- function(w, arg = NULL, cfg = read_config()) {
  if (length(arg) && nzchar(arg)) code <- arg
  else if (interactive() && !nzchar(Sys.getenv("BRIEF_STOCK"))) {
    labels <- paste(w$name, w$code)
    pick <- utils::menu(labels, title = paste0("분석할 관심 종목을 고르세요 (0 = 설정값 ", cfg$stock, ")"))
    code <- if (pick > 0) w$code[pick] else cfg$stock
  } else code <- cfg$stock
  if (!code %in% w$code) stop("data/watchlist.csv에 없는 종목코드입니다: ", code)
  w[w$code == code, , drop = FALSE]
}
