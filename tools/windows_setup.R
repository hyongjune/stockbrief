# GitHub 없이 내 Windows PC에서 매일 아침 브리핑을 받는 설정 (한 번만 실행)
#   RStudio에서 StockBrief.Rproj를 열고:  source("tools/windows_setup.R", encoding = "UTF-8")
# 하는 일
#   1) 필요한 패키지 설치 (jsonlite, xml2, httr2, openssl, pdftools)
#   2) Gemini 키·텔레그램 토큰·chat id를 이 폴더의 .Renviron에 저장 (코드·HTML·로그에는 남지 않음, .gitignore 대상)
#   3) tools/stockbrief_daily.bat 생성: 온라인 수집 → Gemini 분석 → HTML → 08:00에 텔레그램(문구 + 리포트 파일)
#   4) Windows 작업 스케줄러에 평일 07:30 작업 'StockBrief' 등록 (PC가 꺼져 있었으면 켜진 뒤 실행)
#   5) 원하면 지금 바로 시험 실행
# 주의: 제출용 ZIP을 다시 만들 때 .Renviron 파일은 넣지 마세요(키가 들어 있음).
if (.Platform$OS.type != "windows") stop("Windows 전용 설정입니다.")
if (!file.exists("R/load.R")) stop("StockBrief 프로젝트 폴더에서 실행하세요 (StockBrief.Rproj 열기).")
root <- normalizePath(getwd(), winslash = "\\")

message("1) 패키지 확인")
need <- c("jsonlite", "xml2", "httr2", "openssl", "pdftools", "curl")
missing <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")

message("2) 키 저장 (.Renviron)")
ask <- function(label, current) {
  shown <- if (nzchar(current)) " (엔터 = 기존 값 유지)" else ""
  v <- if (is.function(getOption("askpass"))) getOption("askpass")(paste0(label, shown)) else readline(paste0(label, shown, ": "))
  v <- trimws(if (is.null(v)) "" else v)
  if (nzchar(v)) v else current
}
env_path <- file.path(root, ".Renviron")
old <- if (file.exists(env_path)) readLines(env_path, warn = FALSE) else character()
get_old <- function(k) { x <- grep(paste0("^", k, "="), old, value = TRUE); if (length(x)) sub("^[^=]*=", "", x[1]) else "" }
keys <- c(GEMINI_API_KEY = "Gemini API 키 (aistudio.google.com)",
          TELEGRAM_BOT_TOKEN = "텔레그램 봇 토큰 (@BotFather)",
          TELEGRAM_CHAT_ID = "텔레그램 chat id (숫자)")
vals <- vapply(names(keys), function(k) ask(keys[[k]], get_old(k)), "")
keep <- old[!grepl(paste0("^(", paste(names(keys), collapse = "|"), ")="), old)]
writeLines(c(keep, paste0(names(vals), "=", vals)[nzchar(vals)]), env_path)
readRenviron(env_path)
message("   저장: ", env_path, " · 설정된 항목: ", paste(names(vals)[nzchar(vals)], collapse = ", "))

message("3) 실행 파일 만들기")
rscript <- normalizePath(file.path(R.home("bin"), "Rscript.exe"), winslash = "\\")
bat <- file.path(root, "tools", "stockbrief_daily.bat")
writeLines(c("@echo off", "chcp 65001 > nul", paste0('cd /d "', root, '"'),
             "set BRIEF_MODE=live", "set BRIEF_LOCAL=1", "set BRIEF_WAIT=1",
             paste0('"', rscript, '" daily.R >> logs\\pc_daily.log 2>&1')), bat)
message("   ", bat)

message("4) 작업 스케줄러 등록 (평일 07:30)")
ps <- sprintf(paste(
  "$a = New-ScheduledTaskAction -Execute '%s';",
  "$t = New-ScheduledTaskTrigger -Weekly -DaysOfWeek Monday,Tuesday,Wednesday,Thursday,Friday -At 07:30;",
  "$s = New-ScheduledTaskSettingsSet -StartWhenAvailable -WakeToRun -ExecutionTimeLimit (New-TimeSpan -Hours 2);",
  "Register-ScheduledTask -TaskName 'StockBrief' -Action $a -Trigger $t -Settings $s -Force | Out-Null; 'ok'"), bat)
out <- tryCatch(system2("powershell", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-Command", shQuote(ps, type = "cmd")), stdout = TRUE, stderr = TRUE),
                error = function(e) conditionMessage(e))
if (any(grepl("^ok$", out))) message("   등록 완료: 작업 스케줄러 > 'StockBrief'") else {
  message("   PowerShell 등록 실패 → schtasks로 다시 시도")
  out2 <- system2("schtasks", c("/Create", "/F", "/SC", "WEEKLY", "/D", "MON,TUE,WED,THU,FRI", "/ST", "07:30", "/TN", "StockBrief", "/TR", shQuote(bat, type = "cmd")), stdout = TRUE, stderr = TRUE)
  message("   ", paste(out2, collapse = " "))
}
message("   PC가 07:30에 켜져 있어야 합니다(절전 상태는 깨우고, 꺼져 있었으면 켜진 직후 실행). 해제: 작업 스케줄러에서 'StockBrief' 삭제.")

if (interactive() && utils::menu(c("예", "아니오"), title = "5) 지금 시험 실행할까요? (수집·분석 3~5분, 텔레그램에 [시험 발송])") == 1) {
  # 별도 R 프로세스로 실행해 오류가 나도 RStudio 세션은 닫히지 않게 한다.
  Sys.setenv(BRIEF_MODE = "live", BRIEF_LOCAL = "1", BRIEF_TEST_SMS = "1", BRIEF_FORCE = "1")
  code <- system2(rscript, "daily.R")
  Sys.unsetenv(c("BRIEF_TEST_SMS", "BRIEF_FORCE", "BRIEF_LOCAL", "BRIEF_MODE"))
  message(if (code == 0) "시험 실행 완료: 텔레그램을 확인하세요. 리포트: docs/index.html" else "시험 실행 실패: logs/run_log.csv와 콘솔 메시지를 확인하세요.")
}
