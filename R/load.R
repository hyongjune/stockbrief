# 모든 모듈을 불러온다. 프로젝트 루트에서 source("R/load.R", encoding = "UTF-8")
for (f in c("input.R", "analysis.R", "text_mining.R", "explorer_engine.R", "ai_analysis.R", "evidence.R", "body.R",
            "config.R", "financials.R", "digest.R", "pipeline.R", "sms.R"))
  source(file.path("R", f), encoding = "UTF-8")
