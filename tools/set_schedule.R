# config/brief.dcf의 send_time(KST)을 GitHub Actions 예약(UTC)으로 옮긴다.
# 수집·HTML 생성 시간을 위해 발송 30분 전에 시작하고, R이 발송 시각까지 기다린다.
source("R/config.R", encoding = "UTF-8")
cfg <- read_config()
hm <- as.integer(strsplit(cfg$send_time, ":")[[1]])
start <- (hm[1] * 60 + hm[2] - 30 - 9 * 60) %% (24 * 60)
cron <- sprintf("%d %d * * *", start %% 60, start %/% 60)
path <- ".github/workflows/daily-brief.yml"
y <- readLines(path, encoding = "UTF-8")
i <- grep("- cron:", y)
y[i[1]] <- sub("'[^']*'", paste0("'", cron, "'"), y[i[1]])
writeLines(y, path, useBytes = TRUE)
message("발송 ", cfg$send_time, " KST → 예약 시작 ", cron, " (UTC). 변경 파일을 커밋·푸시하세요.")
