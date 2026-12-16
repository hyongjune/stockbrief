# 필요한 패키지 확인. 저장 모드는 jsonlite·xml2만 있으면 됨. 온라인 모드는 httr2·pdftools·openssl 추가.
need <- c("jsonlite", "xml2", "httr2", "openssl")
if (identical(Sys.getenv("BRIEF_MODE"), "live") || "live" %in% commandArgs(TRUE)) need <- c(need, "pdftools")
missing <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  message("패키지 설치: ", paste(missing, collapse = ", "))
  install.packages(missing, repos = "https://cloud.r-project.org")
}
